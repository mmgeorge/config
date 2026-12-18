-- One installation serves one coastal network. Station codes remain stable
-- when operators update names, the polling cadence or alarm thresholds.
CREATE SCHEMA tide;

CREATE DOMAIN tide.station_code AS text
    CONSTRAINT station_code_format CHECK (VALUE ~ '^[A-Z]{3}$');

CREATE TYPE tide.quality AS ENUM ('measured', 'estimated', 'offline');
CREATE TYPE tide.alarm AS ENUM ('unknown', 'normal', 'warning', 'critical');

CREATE TYPE tide.thresholds AS (
    warning numeric,
    critical numeric
);

CREATE TABLE tide.network (
    singleton boolean PRIMARY KEY DEFAULT true CHECK (singleton),
    name text NOT NULL,
    revision integer NOT NULL CHECK (revision > 0),
    time_zone text NOT NULL,
    contact jsonb NOT NULL,
    loaded_at timestamptz NOT NULL DEFAULT CURRENT_TIMESTAMP,
    CONSTRAINT network_contact_shape CHECK (
        jsonb_typeof(contact) = 'object'
        AND contact ?& ARRAY['team', 'channel']
    )
);

CREATE TABLE tide.station (
    code tide.station_code PRIMARY KEY,
    name text NOT NULL CHECK (btrim(name) <> ''),
    latitude numeric(8, 5) NOT NULL CHECK (latitude BETWEEN -90 AND 90),
    longitude numeric(8, 5) NOT NULL CHECK (longitude BETWEEN -180 AND 180),
    interval_minutes smallint NOT NULL CHECK (interval_minutes BETWEEN 1 AND 60),
    sensors text[] NOT NULL CHECK (cardinality(sensors) > 0),
    warning numeric(8, 3) NOT NULL,
    critical numeric(8, 3) NOT NULL,
    enabled boolean NOT NULL DEFAULT true,
    maintenance text,
    CONSTRAINT station_threshold_order CHECK (0 < warning AND warning < critical),
    CONSTRAINT station_maintenance_text CHECK (maintenance IS NULL OR btrim(maintenance) <> '')
);

COMMENT ON COLUMN tide.station.interval_minutes IS
    'Expected minutes between readings, including explicit offline observations.';

CREATE TABLE tide.reading (
    code tide.station_code NOT NULL,
    observed_at timestamptz NOT NULL,
    height numeric(8, 3),
    quality tide.quality NOT NULL,
    received_at timestamptz NOT NULL DEFAULT CURRENT_TIMESTAMP,
    is_measured boolean GENERATED ALWAYS AS (quality = 'measured') STORED,
    CONSTRAINT reading_identity PRIMARY KEY (code, observed_at),
    CONSTRAINT reading_station FOREIGN KEY (code)
        REFERENCES tide.station (code) ON DELETE RESTRICT,
    CONSTRAINT reading_quality_height CHECK ((quality = 'offline') = (height IS NULL))
);

CREATE TABLE tide.correction (
    id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    code tide.station_code NOT NULL,
    observed_at timestamptz NOT NULL,
    changed_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    changed_by text NOT NULL DEFAULT CURRENT_USER,
    previous_height numeric(8, 3),
    revised_height numeric(8, 3),
    previous_quality tide.quality NOT NULL,
    revised_quality tide.quality NOT NULL,
    CONSTRAINT correction_reading FOREIGN KEY (code, observed_at)
        REFERENCES tide.reading (code, observed_at),
    CONSTRAINT correction_changed CHECK (
        (previous_height, previous_quality) IS DISTINCT FROM (revised_height, revised_quality)
    )
);

CREATE INDEX station_sensors ON tide.station USING gin (sensors);
CREATE INDEX station_name ON tide.station (lower(name));

CREATE INDEX reading_latest_measured
    ON tide.reading (code, observed_at DESC)
    INCLUDE (height)
    WHERE is_measured;

CREATE INDEX correction_history
    ON tide.correction (code, observed_at, changed_at DESC);
