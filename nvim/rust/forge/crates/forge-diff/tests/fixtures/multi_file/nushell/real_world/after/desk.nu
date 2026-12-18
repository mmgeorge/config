# Interactive helpers imported with "use desk.nu *".
use stations.nu [station "levels read"]

export-env {
    $env.SURVEY_STATION = ($env.SURVEY_STATION? | default "BAY")
}

def station-codes [] {
    open (path self ../../json/integration/network.json)
    | get stations
    | where enabled
    | each {|site| {value: $site.code, description: $site.name} }
}

export def --env "desk select" [code: string@station-codes] {
    let site = (station $code)
    if not $site.enabled {
        error make {msg: $"($site.name) is under maintenance"}
    }
    $env.SURVEY_STATION = $site.code
}

export def "desk latest" [
    --count (-n): int = 3
] {
    let code = $env.SURVEY_STATION
    try {
        levels read
        | where {|row| $row.code == $code }
        | last $count
    } catch {|error|
        error make {msg: $"Could not read ($code): ($error.msg)"}
    }
}

export alias recent = desk latest --count 5
