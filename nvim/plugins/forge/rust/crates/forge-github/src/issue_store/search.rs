use std::collections::HashSet;

use rusqlite::{Connection, functions::FunctionFlags, params_from_iter, types::Value};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use crate::error::{Result, ensure};
use crate::model::IssueSummary;

const PAGE_SIZE: usize = 100;

/// Search one repository. Conditions on a line intersect, lines form a union.
#[derive(Debug, Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub struct IssueSearch {
    pub query: String,
    pub filters: Vec<Vec<IssueFilter>>,
    pub offset: usize,
    pub hostname: String,
    pub pinned: HashSet<String>,
    pub archived: HashSet<String>,
    pub show_archived: bool,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct IssueFilter {
    pub field: String,
    pub value: String,
}

#[derive(Debug, Serialize)]
pub struct SearchOutput {
    pub issues: Vec<IssueSummary>,
    pub more: bool,
    pub(crate) revision: u64,
}

#[derive(Default)]
struct Conditions {
    values: Vec<Value>,
}

impl Conditions {
    fn bind(&mut self, value: impl Into<Value>) -> String {
        self.values.push(value.into());
        format!("?{}", self.values.len())
    }

    fn line(&mut self, filters: &[IssueFilter]) -> Result<String> {
        let mut matches = Vec::new();
        let mut project = Vec::new();
        for filter in filters {
            let value = &filter.value;
            ensure!(
                !value.is_empty() && !filter.field.is_empty(),
                "empty issue filter"
            );
            match filter.field.as_str() {
                "milestone" | "type" | "author" => {
                    let column = match filter.field.as_str() {
                        "milestone" => "milestone",
                        "type" => "resolved_type",
                        _ => "author",
                    };
                    matches.push(format!("i.{column}={}", self.bind(value.clone())));
                }
                "label" | "assignee" => {
                    let (table, column) = if filter.field == "label" {
                        ("issue_labels", "name")
                    } else {
                        ("issue_assignees", "login")
                    };
                    matches.push(format!(
                        "i.number IN (SELECT issue_number FROM {table} WHERE {column}={})",
                        self.bind(value.clone())
                    ));
                }
                "project" => {
                    let Some((owner, number)) = value.split_once('/') else {
                        return Err("expected project owner/number".into());
                    };
                    let number = number
                        .parse::<i64>()
                        .map_err(|_| "invalid project number")?;
                    project.push(format!(
                        "p.owner={} AND p.number={}",
                        self.bind(owner.to_owned()),
                        self.bind(number)
                    ));
                }
                _ => {
                    let field = self.bind(filter.field.clone());
                    let operator = [">=", "<=", ">", "<"]
                        .into_iter()
                        .find(|op| value.starts_with(op))
                        .unwrap_or("=");
                    let term = value.strip_prefix(operator).unwrap_or(value);
                    let condition = if let Ok(n) = term.parse::<f64>() {
                        ensure!(n.is_finite(), "invalid numeric filter");
                        let numeric = self.bind(n);
                        if operator == "=" {
                            format!(
                                "(value_number={numeric} OR value_text={})",
                                self.bind(term.to_owned())
                            )
                        } else {
                            format!("value_number{operator}{numeric}")
                        }
                    } else {
                        let text = self.bind(term.to_owned());
                        if operator == "=" {
                            format!("(value_text={text} OR value_date={text})")
                        } else {
                            format!("value_date{operator}{text}")
                        }
                    };
                    project.push(format!(
                        "p.item_id IN (SELECT item_id FROM issue_project_fields WHERE name={field} AND {condition})"
                    ));
                }
            }
        }
        if !project.is_empty() {
            matches.push(format!(
                "i.number IN (SELECT p.issue_number FROM issue_projects p WHERE {})",
                project.join(" AND ")
            ));
        }
        ensure!(!matches.is_empty(), "empty issue filter line");
        Ok(format!("({})", matches.join(" AND ")))
    }
}

fn fuzzy(title: &str, query: &str) -> Option<i64> {
    let mut letters = title.chars().flat_map(char::to_lowercase).enumerate();
    let mut score = 0;
    for needle in query.chars() {
        let (index, _) = letters.find(|(_, c)| *c == needle)?;
        score += i64::try_from(index).ok()?;
    }
    Some(score)
}

pub(super) fn run(db: &Connection, repo: &str, request: IssueSearch) -> Result<SearchOutput> {
    let revision = db.query_row(
        "SELECT revision FROM sync_state WHERE scope='open'",
        [],
        |r| r.get(0),
    )?;
    let mut conditions = Conditions::default();
    let lines = request
        .filters
        .iter()
        .map(|line| conditions.line(line))
        .collect::<Result<Vec<_>>>()?;
    let mut predicate = "i.state='OPEN'".to_owned();
    if !lines.is_empty() {
        predicate.push_str(&format!(" AND ({})", lines.join(" OR ")));
    }
    let flags = FunctionFlags::SQLITE_UTF8 | FunctionFlags::SQLITE_DETERMINISTIC;
    let mut order = String::new();
    if !request.pinned.is_empty() || !request.archived.is_empty() || request.show_archived {
        let prefix = format!("{}/{repo}#", request.hostname);
        let (pinned, archived) = (request.pinned, request.archived);
        db.create_scalar_function("issue_marker", 1, flags, move |ctx| {
            let number: i64 = ctx.get(0)?;
            let key = format!("{:x}", Sha256::digest(format!("{prefix}{number}")));
            Ok(if archived.contains(&key) != request.show_archived {
                -1
            } else {
                i32::from(pinned.contains(&key))
            })
        })?;
        predicate.push_str(" AND issue_marker(i.number)>=0");
        order.push_str("issue_marker(i.number) DESC,");
    }
    let text = request.query.trim();
    let mut source = "issues i";
    if !text.is_empty() {
        let terms = text
            .split(|c: char| !c.is_alphanumeric())
            .filter(|s| !s.is_empty())
            .map(|term| format!("\"{term}\"*"))
            .collect::<Vec<_>>();
        let mut direct = false;
        if !terms.is_empty() {
            let pattern = conditions.bind(format!("title : ({})", terms.join(" AND ")));
            let joined = "issue_search JOIN issues i ON i.number=issue_search.rowid";
            let check = format!(
                "SELECT EXISTS(SELECT 1 FROM {joined} WHERE {predicate} AND issue_search MATCH {pattern})"
            );
            direct = db.query_row(&check, params_from_iter(&conditions.values), |r| r.get(0))?;
            if direct {
                source = joined;
                predicate.push_str(&format!(" AND issue_search MATCH {pattern}"));
                let title = conditions.bind(text.to_owned());
                order.push_str(&format!(
                    "(i.title={title} COLLATE NOCASE) DESC,(instr(lower(i.title),lower({title}))>0) DESC,rank,"
                ));
            } else {
                conditions.values.pop();
            }
        }
        if !direct {
            let query = text.to_lowercase();
            db.create_scalar_function("issue_fuzzy", 1, flags, move |ctx| {
                Ok(fuzzy(ctx.get_raw(0).as_str()?, &query))
            })?;
            predicate.push_str(" AND issue_fuzzy(i.title) IS NOT NULL");
            order.push_str("issue_fuzzy(i.title),");
        }
    }
    let offset = conditions.bind(i64::try_from(request.offset)?);
    let limit = PAGE_SIZE + 1;
    let sql = format!(
        "SELECT {} FROM {source} WHERE {predicate} ORDER BY {order}i.updated_at DESC,i.number
         LIMIT {limit} OFFSET {offset}",
        super::SUMMARY
    );
    let mut statement = db.prepare(&sql)?;
    let mut rows = statement.query(params_from_iter(&conditions.values))?;
    let mut issues = Vec::new();
    while let Some(row) = rows.next()? {
        if issues.len() == PAGE_SIZE {
            return Ok(SearchOutput {
                issues,
                more: true,
                revision,
            });
        }
        issues.push(super::summary(db, repo, row)?);
    }
    Ok(SearchOutput {
        issues,
        more: false,
        revision,
    })
}
