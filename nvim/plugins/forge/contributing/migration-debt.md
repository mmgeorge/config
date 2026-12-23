# Harness migration debt

The history schema retains the nullable `session.auto_compaction_attempt_turn_id`
column from Forge's retired automatic compaction. The rollback fingerprint still
includes its stored value. Session execution no longer reads or sets the column.
