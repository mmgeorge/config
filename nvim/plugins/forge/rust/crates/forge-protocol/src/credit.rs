/// Number of output frames processed in one editor batch.
#[derive(Debug, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub struct Consumption {
  pub frames: usize,
}

impl crate::RpcRequest for Consumption {
  type Response = ();

  const METHOD: &'static str = "host.transport.consumed";
}
