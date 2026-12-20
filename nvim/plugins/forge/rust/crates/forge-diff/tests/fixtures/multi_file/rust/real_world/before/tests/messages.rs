use nightline::{
    ServiceId, Span,
    feed::{Archive, Feed, NIGHT_FERRY},
    wire::{Advisory, Priority, Sequence, decode},
};

const DELAY: &str = r#"{
    "header": { "sourceId": "中央", "sequence": 42 },
    "to": "HBR",
    "serviceId": 41,
    "effectiveAt": "24:02",
    "type": "delay",
    "payload": { "duration": 9 }
}"#;

const DIVERSION: &str = r#"{
    "header": { "sender": "Île", "sequence": 43, "priority": "high" },
    "to": { "region": "north", "except": ["BAY"] },
    "train": 76,
    "effectiveAt": "23:20",
    "type": "platform_change",
    "payload": { "to": 4, "reason": "Lift repair" }
}"#;

macro_rules! round_trips {
    ($($name:ident => $input:expr, $service:literal, $priority:ident);+ $(;)?) => {
        $(
            #[test]
            fn $name() -> serde_json::Result<()> {
                let message = decode($input)?;
                assert_eq!(message.service_id, ServiceId($service));
                assert_eq!(message.header.priority, Priority::$priority);
                let encoded = message.encode()?;
                assert_eq!(decode(&encoded)?, message);
                Ok(())
            }
        )+
    };
}

round_trips! {
    overnight_delay => DELAY, 41, Normal;
    regional_diversion => DIVERSION, 76, Immediate;
}

#[test]
fn normal_updates_omit_local_metadata() -> serde_json::Result<()> {
    let mut message = decode(DELAY)?;
    message.received_locally = true;
    let value = serde_json::to_value(&message)?;
    assert!(value.get("receivedLocally").is_none());
    assert!(value["header"].get("priority").is_none());
    assert_eq!(value["effectiveAt"], "24:02");
    assert_eq!(message.advisory, Advisory::Delay { duration: Span(9) });
    assert!(!message.is_current(Some(Sequence(42)), message.effective_at));
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
#[tracing::instrument(name = "controller.archive")]
async fn load_the_affected_service() {
    let message = decode(DELAY).unwrap();
    let rows = [(ServiceId(41), NIGHT_FERRY)];
    let archive = Archive(&rows);
    let schedule = archive.fetch(message.service_id).await.unwrap();
    assert!(schedule.contains("中央"));
}
