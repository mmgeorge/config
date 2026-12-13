mod deadline;
mod references;
mod transitions;

use anyhow::Result;
use forge_plan::PlanFlowEdge;
mod flow_edge_tests {
    use super::*;

    #[test]
    fn flow_edge_codec_preserves_nested_wire_fields_and_validates_relations() -> Result<()> {
        let wire = concat!(
            r#"{"relation":"call","target":{"kind":"planned_entity","entity":"Service"},"#,
            r#""callable":{"kind":"method","name":"start"},"payload_type":"Request","#,
            r#""return_type":{"value_type":"Response","error_type":"Failure"},"#,
            r#""expansion":[{"relation":"send","target":{"kind":"planned_entity","entity":"Worker"},"#,
            r#""payload_type":"Job","expansion":[],"branches":[]}],"#,
            r#""branches":[{"condition":"ready","edges":[{"relation":"construct","#,
            r#""target":{"kind":"planned_entity","entity":"Response"},"expansion":[],"branches":[]}]}]}"#,
        );
        let edge: PlanFlowEdge = serde_json::from_str(wire)?;
        assert_eq!(serde_json::to_string(&edge)?, wire);

        let invalid = wire.replace(r#""relation":"send""#, r#""relation":"construct""#);
        let error = serde_json::from_str::<PlanFlowEdge>(&invalid).unwrap_err();
        assert!(
            error
                .to_string()
                .contains("construction does not accept callable or payload fields")
        );
        Ok(())
    }
}
