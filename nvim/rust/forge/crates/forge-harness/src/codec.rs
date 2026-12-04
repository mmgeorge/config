use serde::Serialize;
use serde::de::DeserializeOwned;

struct StackSafe<'value, Value: ?Sized>(&'value Value);

impl<Value: Serialize + ?Sized> Serialize for StackSafe<'_, Value> {
    fn serialize<Serializer: serde::Serializer>(
        &self,
        serializer: Serializer,
    ) -> Result<Serializer::Ok, Serializer::Error> {
        self.0.serialize(serde_stacker::Serializer::new(serializer))
    }
}

/// Decode complete JSON with stack growth instead of a total nesting limit.
pub(crate) fn from_str<Value: DeserializeOwned>(source: &str) -> Result<Value, serde_json::Error> {
    let mut reader = serde_json::Deserializer::from_str(source);
    reader.disable_recursion_limit();
    let value = Value::deserialize(serde_stacker::Deserializer::new(&mut reader))?;
    reader.end()?;
    Ok(value)
}

/// Decode persisted bytes while preserving the JSON parser's UTF-8 diagnostics.
pub(crate) fn from_slice<Value: DeserializeOwned>(
    source: &[u8],
) -> Result<Value, serde_json::Error> {
    let mut reader = serde_json::Deserializer::from_slice(source);
    reader.disable_recursion_limit();
    let value = Value::deserialize(serde_stacker::Deserializer::new(&mut reader))?;
    reader.end()?;
    Ok(value)
}

/// Serialize complete JSON without consuming call-stack space per nested branch.
pub(crate) fn to_vec<Value: Serialize + ?Sized>(
    value: &Value,
) -> Result<Vec<u8>, serde_json::Error> {
    let mut bytes = Vec::new();
    to_writer(&mut bytes, value)?;
    Ok(bytes)
}

/// Serialize a typed payload into a writer with stack growth for nested content.
pub(crate) fn to_writer<Value: Serialize + ?Sized>(
    writer: impl std::io::Write,
    value: &Value,
) -> Result<(), serde_json::Error> {
    value.serialize(serde_stacker::Serializer::new(
        &mut serde_json::Serializer::new(writer),
    ))
}

/// Serialize persisted JSON with readable indentation and stack growth.
pub(crate) fn to_vec_pretty<Value: Serialize + ?Sized>(
    value: &Value,
) -> Result<Vec<u8>, serde_json::Error> {
    let mut bytes = Vec::new();
    value.serialize(serde_stacker::Serializer::new(
        &mut serde_json::Serializer::pretty(&mut bytes),
    ))?;
    Ok(bytes)
}

/// Produce editable UTF-8 JSON using the complete persisted representation.
pub(crate) fn to_string_pretty<Value: Serialize + ?Sized>(
    value: &Value,
) -> Result<String, serde_json::Error> {
    serde_json::to_string_pretty(&StackSafe(value))
}

pub(crate) fn to_string<Value: Serialize + ?Sized>(
    value: &Value,
) -> Result<String, serde_json::Error> {
    serde_json::to_string(&StackSafe(value))
}

/// Build a JSON value without a recursive serialization limit.
pub(crate) fn to_value<Value: Serialize>(
    value: Value,
) -> Result<serde_json::Value, serde_json::Error> {
    value.serialize(serde_stacker::Serializer::new(
        serde_json::value::Serializer,
    ))
}

/// Compare serialized JSON without building value trees for the byte-identical case.
///
/// JSON object order can differ between equivalent runtime records. Compare their
/// canonical values when the streamed representation differs.
pub(crate) fn json_eq<Value: Serialize + ?Sized>(
    previous: &Value,
    next: &Value,
) -> Result<bool, serde_json::Error> {
    struct Compare<'bytes> {
        remaining: &'bytes [u8],
        differs: bool,
    }

    impl std::io::Write for Compare<'_> {
        fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
            let Some(remaining) = self.remaining.strip_prefix(bytes) else {
                self.differs = true;
                return Err(std::io::ErrorKind::InvalidData.into());
            };
            self.remaining = remaining;
            Ok(bytes.len())
        }

        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }

    let bytes = to_vec(previous)?;
    let mut compare = Compare {
        remaining: &bytes,
        differs: false,
    };
    match to_writer(&mut compare, next) {
        Ok(()) if compare.remaining.is_empty() => Ok(true),
        Err(error) if !compare.differs => Err(error),
        _ => {
            drop(bytes);
            Ok(to_value(previous)? == to_value(next)?)
        }
    }
}

/// Decode a retained JSON value with the same stack behavior as persisted bytes.
pub(crate) fn from_value<Value: DeserializeOwned>(
    source: serde_json::Value,
) -> Result<Value, serde_json::Error> {
    Value::deserialize(serde_stacker::Deserializer::new(source))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn json_equality_ignores_object_order_and_compares_complete_values()
    -> Result<(), serde_json::Error> {
        struct OrderedObject([(&'static str, &'static str); 2]);

        impl Serialize for OrderedObject {
            fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
                serializer.collect_map(self.0)
            }
        }

        let previous = OrderedObject([("first", "a"), ("second", "日本語")]);
        let reordered = OrderedObject([("second", "日本語"), ("first", "a")]);
        let changed = OrderedObject([("first", "a"), ("second", "日本")]);
        assert!(json_eq(&previous, &previous)?);
        assert!(json_eq(&previous, &reordered)?);
        assert!(!json_eq(&previous, &changed)?);
        Ok(())
    }
}
