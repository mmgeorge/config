use std::collections::HashMap;

use crate::error::{Context, Result, ensure};

use super::document::{
    ChangeAction, EntityChangeAction, EntityReference, PlanDocument, PlanFlowEdge, PlanSubtask,
};

/// Rename a newly added entity and update its references in a validated working document.
pub fn rename_added_entity(
    document: &PlanDocument,
    entity_name: &str,
    new_name: &str,
) -> Result<PlanDocument> {
    let index = document
        .entity_changes
        .iter()
        .position(|entity| entity.name == entity_name)
        .with_context(|| format!("program entity `{entity_name}` does not exist"))?;
    ensure!(
        document.entity_changes[index].action == EntityChangeAction::Add,
        "only newly added plan entities can be renamed"
    );
    ensure!(new_name != entity_name, "choose a different program entity name");
    ensure!(
        !document
            .entity_changes
            .iter()
            .any(|entity| entity.name == new_name),
        "program entity `{new_name}` already exists"
    );

    let mut updated = document.clone();
    updated.entity_changes[index].name = new_name.to_owned();
    propagate_entity_rename(&mut updated, entity_name, new_name);
    propagate_member_rename(&mut updated);
    updated.validate()?;
    updated.version = document.version.saturating_add(1);
    Ok(updated)
}

fn propagate_entity_rename(document: &mut PlanDocument, from: &str, to: &str) {
    let rename = |value: &mut String| {
        if value.as_str() == from {
            *value = to.to_owned();
        }
    };
    replace_identifier_occurrences(&mut document.title, from, to);
    replace_identifier_occurrences(&mut document.overview, from, to);
    if let Some(usage) = &mut document.usage {
        replace_identifier_occurrences(&mut usage.command, from, to);
        replace_identifier_occurrences(&mut usage.expected_result, from, to);
    }
    for assumption in &mut document.assumptions {
        replace_identifier_occurrences(assumption, from, to);
    }
    for dependency in &mut document.dependencies {
        replace_identifier_occurrences(&mut dependency.justification, from, to);
    }
    for entity in &mut document.entity_changes {
        replace_identifier_occurrences(&mut entity.description, from, to);
        for member in &mut entity.members {
            if let Some(description) = &mut member.description {
                replace_identifier_occurrences(description, from, to);
            }
            if let Some(type_name) = &mut member.type_name {
                replace_identifier_occurrences(type_name, from, to);
            }
            for parameter in &mut member.parameters {
                replace_identifier_occurrences(&mut parameter.type_name, from, to);
            }
            if let Some(return_type) = &mut member.return_type {
                replace_identifier_occurrences(return_type, from, to);
            }
        }
        for variant in &mut entity.variants {
            if let Some(description) = &mut variant.description {
                replace_identifier_occurrences(description, from, to);
            }
            for field in &mut variant.fields {
                replace_identifier_occurrences(&mut field.type_name, from, to);
            }
        }
        if let Some(EntityReference::PlannedEntity { entity }) = &mut entity.extends {
            rename(entity);
        }
        for reference in &mut entity.conforms_to {
            if let EntityReference::PlannedEntity { entity } = reference {
                rename(entity);
            }
        }
    }
    for flow in &mut document.flows {
        replace_identifier_occurrences(&mut flow.title, from, to);
        replace_identifier_occurrences(&mut flow.description, from, to);
        rename_planned_reference(&mut flow.source, from, to);
        propagate_flow_edge_rename(&mut flow.edges, from, to);
    }
    for task in document
        .stages
        .iter_mut()
        .flat_map(|stage| &mut stage.tasks)
    {
        replace_identifier_occurrences(&mut task.title, from, to);
        replace_identifier_occurrences(&mut task.description, from, to);
        for file in &mut task.files {
            for subtask in &mut file.subtasks {
                if let Some(entities) = subtask.owned_entities_mut() {
                    for entity in entities {
                        rename(entity);
                    }
                }
                match subtask {
                    PlanSubtask::Work(work) => {
                        replace_identifier_occurrences(&mut work.description, from, to);
                    }
                    PlanSubtask::Test(test) => {
                        replace_identifier_occurrences(&mut test.behavior, from, to);
                        for entity in &mut test.covers_entities {
                            rename(entity);
                        }
                    }
                }
            }
        }
    }
}

fn propagate_member_rename(document: &mut PlanDocument) {
    let rename_by_entity = document
        .entity_changes
        .iter()
        .filter_map(|entity| {
            let rename_list = entity
                .members
                .iter()
                .filter(|member| member.action == ChangeAction::Rename)
                .filter_map(|member| {
                    member
                        .renamed_from
                        .as_ref()
                        .map(|previous| (previous.clone(), member.name.clone()))
                })
                .collect::<HashMap<_, _>>();
            (!rename_list.is_empty()).then(|| (entity.name.clone(), rename_list))
        })
        .collect::<HashMap<_, _>>();
    if rename_by_entity.is_empty() {
        return;
    }
    for flow in &mut document.flows {
        propagate_member_rename_in_edges(&mut flow.edges, &rename_by_entity);
    }
}

fn propagate_member_rename_in_edges(
    edge_list: &mut [PlanFlowEdge],
    rename_by_entity: &HashMap<String, HashMap<String, String>>,
) {
    for edge in edge_list {
        if let EntityReference::PlannedEntity { entity } = &edge.target
            && let Some(rename_by_name) = rename_by_entity.get(entity)
            && let Some(callable) = edge.callable_mut()
            && let Some(replacement) = rename_by_name.get(&callable.name)
        {
            callable.name.clone_from(replacement);
        }
        propagate_member_rename_in_edges(&mut edge.expansion, rename_by_entity);
        for branch in &mut edge.branches {
            propagate_member_rename_in_edges(&mut branch.edges, rename_by_entity);
        }
    }
}

fn propagate_flow_edge_rename(edge_list: &mut [PlanFlowEdge], from: &str, to: &str) {
    for edge in edge_list {
        if let Some(callable) = edge.callable_mut() {
            replace_identifier_occurrences(&mut callable.name, from, to);
        }
        if let Some(payload_type) = edge.payload_type_mut() {
            replace_identifier_occurrences(payload_type, from, to);
        }
        if let Some(return_type) = edge.return_type_mut() {
            replace_identifier_occurrences(&mut return_type.value_type, from, to);
            if let Some(error_type) = &mut return_type.error_type {
                replace_identifier_occurrences(error_type, from, to);
            }
        }
        rename_planned_reference(&mut edge.target, from, to);
        propagate_flow_edge_rename(&mut edge.expansion, from, to);
        for branch in &mut edge.branches {
            replace_identifier_occurrences(&mut branch.condition, from, to);
            propagate_flow_edge_rename(&mut branch.edges, from, to);
        }
    }
}

fn rename_planned_reference(reference: &mut EntityReference, from: &str, to: &str) {
    if let EntityReference::PlannedEntity { entity } = reference
        && entity.as_str() == from
    {
        *entity = to.to_owned();
    }
}

fn replace_identifier_occurrences(value: &mut String, from: &str, to: &str) {
    if from.is_empty() {
        return;
    }
    let mut result = String::new();
    let mut end = 0;
    for (offset, _) in value.char_indices() {
        if offset < end || !value[offset..].starts_with(from) {
            continue;
        }
        let previous = value[..offset].chars().next_back();
        let next = value[offset + from.len()..].chars().next();
        if previous.is_some_and(is_identifier_character) || next.is_some_and(is_identifier_character)
        {
            continue;
        }
        result.push_str(&value[end..offset]);
        result.push_str(to);
        end = offset + from.len();
    }
    if end > 0 {
        result.push_str(&value[end..]);
        *value = result;
    }
}

fn is_identifier_character(character: char) -> bool {
    character.is_alphanumeric() || character == '_'
}
