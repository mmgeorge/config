CREATE TABLE IF NOT EXISTS issues (
    number INTEGER PRIMARY KEY,
    node_id TEXT NOT NULL,
    title TEXT NOT NULL,
    body TEXT NOT NULL,
    state TEXT NOT NULL,
    state_reason TEXT,
    url TEXT NOT NULL,
    author TEXT NOT NULL COLLATE NOCASE,
    issue_type TEXT,
    resolved_type TEXT,
    milestone TEXT COLLATE NOCASE,
    comments_count INTEGER NOT NULL,
    parent_number INTEGER,
    sub_issues_count INTEGER NOT NULL,
    created_at INTEGER,
    updated_at INTEGER,
    body_edited INTEGER NOT NULL
) STRICT;
CREATE INDEX IF NOT EXISTS issues_activity ON issues(state, updated_at DESC, number);
CREATE INDEX IF NOT EXISTS issues_milestone ON issues(state, milestone, updated_at DESC);
CREATE INDEX IF NOT EXISTS issues_type ON issues(state, resolved_type, updated_at DESC);
CREATE INDEX IF NOT EXISTS issues_author ON issues(state, author, updated_at DESC);

CREATE TABLE IF NOT EXISTS issue_labels (
    issue_number INTEGER NOT NULL REFERENCES issues(number) ON DELETE CASCADE,
    name TEXT NOT NULL COLLATE NOCASE,
    color TEXT,
    description TEXT,
    PRIMARY KEY(issue_number, name)
) STRICT;
CREATE INDEX IF NOT EXISTS labels_by_name ON issue_labels(name, issue_number);

CREATE TABLE IF NOT EXISTS issue_assignees (
    issue_number INTEGER NOT NULL REFERENCES issues(number) ON DELETE CASCADE,
    login TEXT NOT NULL COLLATE NOCASE,
    PRIMARY KEY(issue_number, login)
) STRICT;
CREATE INDEX IF NOT EXISTS assignees_by_login ON issue_assignees(login, issue_number);

CREATE TABLE IF NOT EXISTS issue_projects (
    item_id TEXT PRIMARY KEY,
    issue_number INTEGER NOT NULL REFERENCES issues(number) ON DELETE CASCADE,
    project_id TEXT NOT NULL,
    owner TEXT NOT NULL COLLATE NOCASE,
    number INTEGER NOT NULL,
    title TEXT NOT NULL,
    UNIQUE(issue_number, project_id)
) STRICT;
CREATE INDEX IF NOT EXISTS projects_by_owner ON issue_projects(owner, number, issue_number);
CREATE INDEX IF NOT EXISTS projects_by_id ON issue_projects(project_id, issue_number);

CREATE TABLE IF NOT EXISTS issue_project_fields (
    item_id TEXT NOT NULL REFERENCES issue_projects(item_id) ON DELETE CASCADE,
    field_id TEXT NOT NULL,
    name TEXT NOT NULL COLLATE NOCASE,
    kind TEXT NOT NULL,
    value_id TEXT,
    value_text TEXT COLLATE NOCASE,
    value_number REAL,
    value_date TEXT,
    position INTEGER NOT NULL,
    PRIMARY KEY(item_id, field_id, position)
) STRICT;
CREATE INDEX IF NOT EXISTS fields_by_text ON issue_project_fields(name, value_text, item_id);
CREATE INDEX IF NOT EXISTS fields_by_number ON issue_project_fields(name, value_number, item_id);
CREATE INDEX IF NOT EXISTS fields_by_date ON issue_project_fields(name, value_date, item_id);
CREATE INDEX IF NOT EXISTS fields_by_id ON issue_project_fields(field_id, value_id, item_id);

CREATE VIRTUAL TABLE IF NOT EXISTS issue_search USING fts5(
    title, labels, body, tokenize='unicode61', prefix='2 3 4'
);

CREATE TABLE IF NOT EXISTS sync_state (
    scope TEXT PRIMARY KEY,
    cursor TEXT,
    fetched INTEGER NOT NULL DEFAULT 0,
    total INTEGER,
    complete INTEGER NOT NULL DEFAULT 0,
    high_water INTEGER,
    last_checked_at INTEGER,
    revision INTEGER NOT NULL DEFAULT 0
) STRICT;
INSERT OR IGNORE INTO sync_state(scope) VALUES ('open'), ('all');
