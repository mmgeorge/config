use stations.nu [station "levels read" "levels summarize"]
use stations.nu display

# Print one record per station, optionally restricted to direct measurements.
def main [
    --measured (-m)  # Exclude estimates and offline entries
    ...codes: string
] {
    let selected = ($codes | each {|code| station $code | get code })
    levels read --measured=$measured
    | where {|row| ($selected | is-empty) or $row.code in $selected }
    | levels summarize
}

def longest-gap [moments: list] {
    mut previous = null
    mut longest = 0sec
    for instant in $moments {
        if $previous != null {
            let gap = $instant - $previous
            if $gap > $longest {
                $longest = $gap
            }
        }
        $previous = $instant
    }
    $longest
}

# Print the longest gap between consecutive samples.
def "main gaps" [code: string] {
    let site = (station $code)
    let moments = (levels read --measured | where code == $site.code | get at)
    let longest = (longest-gap $moments)
    {station: $site.name, longest: $longest, interval: ($site.interval * 1min)}
}

# Show the timeline for a single station.
def "main history" [
    code: string
    --alerts-only (-a)
] {
    let site = (station $code)
    levels read
    | where {|row| $row.code == $site.code }
    | where {|row| (not $alerts_only) or $row.status != "normal" }
    | each {|row| {time: $row.at, message: (display describe $row)} }
}
