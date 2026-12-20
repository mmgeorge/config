# Read the night desk register and calculate a status for each observation.
export const default_network = path self ../../json/integration/network.json
export const default_log = path self ../../data/levels.csv

const levels = [normal watch critical]

# Resolve a station by code or by the name printed on its cabinet.
export def station [
    name: string
    --network: path = $default_network
] {
    let sites = (open $network | get stations)
    let matches = ($sites | where {|site|
        $site.code == ($name | str upcase) or $site.name == $name
    })
    match ($matches | length) {
        0 => { error make {msg: $"Unknown station ($name)"} }
        1 => { $matches | first }
        _ => { error make {msg: $"Ambiguous station ($name)"} }
    }
}

def height-band [height: float, thresholds: record] {
    if $height >= $thresholds.critical {
        $levels.2
    } else if $height >= $thresholds.warning {
        $levels.1
    } else {
        $levels.0
    }
}

# Keep offline intervals for the operator, even when a sample has no height.
export def "levels read" [
    path: path = $default_log
    --network: path = $default_network
    --measured (-m)
] {
    let stations = (open $network | get stations | group-by code)
    open $path --raw
    | from csv --no-infer
    | where {|row| (not $measured) or $row.quality == "measured" }
    | each {|row|
        let site = ($stations | get $row.code | first)
        let instant = ($row.observed_at | into datetime)
        if $row.quality == "offline" {
            {code: $row.code, at: $instant, height: null, status: "offline"}
        } else {
            let height = ($row.height | into float)
            {
                code: $row.code
                at: $instant
                height: $height
                status: (height-band $height $site.levels)
            }
        }
    }
    | sort-by at code
}

# Summarize observed heights independently for each station.
export def "levels summarize" []: table -> table {
    $in
    | group-by code
    | transpose code rows
    | each {|group|
        let heights = ($group.rows | get height | compact)
        let alerts = ($group.rows | where status in [watch critical])
        let samples = ($heights | length)
        {
            code: $group.code
            samples: $samples
            gaps: (($group.rows | length) - $samples)
            minimum: (if ($samples > 0) { $heights | math min })
            maximum: (if ($heights | is-not-empty) { $heights | math max })
            alerts: ($alerts | length)
        }
    }
    | sort-by code
}

export alias peaks = levels summarize

export module display {
    export def describe [reading: record] {
        match $reading.status {
            "offline" => { $"($reading.code) · no signal" }
            "watch" => { $"($reading.code) ⚠ ($reading.height) m" }
            "critical" => { $"($reading.code) ↑↑ ($reading.height) m" }
            _ => { $"($reading.code) · ($reading.height) m" }
        }
    }
}
