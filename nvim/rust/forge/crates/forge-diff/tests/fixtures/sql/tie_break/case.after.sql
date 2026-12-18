SELECT event_id, actor, occurred_at
FROM audit_events
WHERE tenant_id = 81
ORDER BY occurred_at DESC, event_id DESC
LIMIT 50;
