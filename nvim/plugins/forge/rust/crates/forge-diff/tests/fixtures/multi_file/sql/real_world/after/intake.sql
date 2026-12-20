-- Publish a complete network revision. Keep removed stations for historical
-- reports and disable polling until a later revision includes them again.
CREATE PROCEDURE tide.configure(IN document jsonb)
LANGUAGE plpgsql
AS $configure$
DECLARE
    incoming integer := (document ->> 'revision')::integer;
    current_revision integer;
BEGIN
    LOCK TABLE tide.network IN SHARE ROW EXCLUSIVE MODE;
    SELECT revision INTO current_revision FROM tide.network;
    IF incoming <= current_revision THEN
        RAISE EXCEPTION 'Network revision % must be newer than %', incoming, current_revision;
    END IF;

    IF document -> 'stations' IS NULL
       OR jsonb_typeof(document -> 'stations') <> 'array'
       OR jsonb_array_length(document -> 'stations') = 0 THEN
        RAISE EXCEPTION 'A network needs at least one station';
    END IF;

    INSERT INTO tide.network (name, revision, time_zone, contact)
    VALUES (document ->> 'name', incoming, document ->> 'timeZone', document -> 'contact')
    ON CONFLICT (singleton) DO UPDATE
    SET name = EXCLUDED.name,
        revision = EXCLUDED.revision,
        time_zone = EXCLUDED.time_zone,
        contact = EXCLUDED.contact,
        loaded_at = CURRENT_TIMESTAMP;

    UPDATE tide.station AS old
    SET enabled = false
    WHERE old.enabled AND NOT EXISTS (
        SELECT 1 FROM jsonb_array_elements(document -> 'stations') AS candidate(item)
        WHERE item ->> 'code' = old.code
    );

    INSERT INTO tide.station (
        code, name, latitude, longitude, interval_minutes, sensors,
        warning, critical, enabled, maintenance
    )
    SELECT item.code,
           item.name,
           item.coordinates[1],
           item.coordinates[2],
           item.interval,
           item.sensors,
           (item.levels ->> 'warning')::numeric,
           (item.levels ->> 'critical')::numeric,
           item.enabled,
           item.maintenance
    FROM jsonb_to_recordset(document -> 'stations') AS item(
        code text, name text, coordinates numeric[], "interval" smallint,
        sensors text[], levels jsonb, enabled boolean, maintenance text
    )
    ON CONFLICT (code) DO UPDATE
    SET name = EXCLUDED.name,
        latitude = EXCLUDED.latitude,
        longitude = EXCLUDED.longitude,
        interval_minutes = EXCLUDED.interval_minutes,
        sensors = EXCLUDED.sensors,
        warning = EXCLUDED.warning,
        critical = EXCLUDED.critical,
        enabled = EXCLUDED.enabled,
        maintenance = EXCLUDED.maintenance;
END;
$configure$;

CREATE FUNCTION tide.record_correction()
RETURNS trigger
LANGUAGE plpgsql
AS $audit$
BEGIN
    INSERT INTO tide.correction (
        code, observed_at, previous_height, revised_height,
        previous_quality, revised_quality
    )
    VALUES (
        NEW.code, NEW.observed_at, OLD.height, NEW.height,
        OLD.quality, NEW.quality
    );
    RETURN NEW;
END;
$audit$;

CREATE TRIGGER audit_revised_reading
AFTER UPDATE OF height, quality ON tide.reading
FOR EACH ROW
WHEN (OLD.height IS DISTINCT FROM NEW.height OR OLD.quality IS DISTINCT FROM NEW.quality)
EXECUTE FUNCTION tide.record_correction();

-- An outage can carry a NULL height. Compare both fields together.
CREATE FUNCTION tide.accepts_revision(
    old_height numeric, old_quality tide.quality,
    new_height numeric, new_quality tide.quality
)
RETURNS boolean
LANGUAGE sql
IMMUTABLE
AS $policy$
    SELECT new_quality <= old_quality
       AND (old_height, old_quality) IS DISTINCT FROM (new_height, new_quality);
$policy$;

-- A delayed estimate cannot replace an instrument reading. A fresh instrument
-- reading can resolve an outage or correct a previous measurement.
CREATE FUNCTION tide.accept_reading(
    station tide.station_code,
    stamp timestamptz,
    metres numeric,
    source_quality tide.quality
)
RETURNS boolean
LANGUAGE plpgsql
AS $accept$
BEGIN
    INSERT INTO tide.reading AS prior (code, observed_at, height, quality)
    VALUES (station, stamp, metres, source_quality)
    ON CONFLICT (code, observed_at) DO UPDATE
    SET height = EXCLUDED.height,
        quality = EXCLUDED.quality,
        received_at = clock_timestamp()
    WHERE tide.accepts_revision(
        prior.height, prior.quality, EXCLUDED.height, EXCLUDED.quality
    );

    RETURN FOUND;
END;
$accept$;
