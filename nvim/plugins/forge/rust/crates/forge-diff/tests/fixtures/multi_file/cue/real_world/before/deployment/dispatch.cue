package estuary

import (
    "list"
    str "strings"
)

// External labels remain stable across station renames.
let namespace = "estuary"
let active = [for station in fleet.stations if station.enabled {station}]

#Route: {
    station!: #Code @json(station)
    topic!: #Topic
    transport!: #Network | #Radio
    interval!: #Interval
    levels!: #Levels
    unit!: string
}

routes: [#Topic]: #Route
routes: {
    for site in active
    for probe in site.probes
    if probe.enabled {
        let path = "\(namespace)/\(str.ToLower(site.code))/\(probe.kind)"
        (path): {
            station: site.code
            topic: path
            transport: site.transport
            interval: probe.interval
            levels: probe.levels
            unit: probe.unit
        }
    }
}

directory: {
    for index, gauge in fleet.stations {
        "\(gauge.code)": {
            slot: index + 1
            name: gauge.name
            enabled: gauge.enabled
            levels: gauge.levels
            if gauge.enabled {
                heartbeat: gauge.topic
                sensors: [for probe in gauge.probes if probe.enabled {probe.kind}]
            }
            if !gauge.enabled {
                status: "offline"
            }
        }
    }
}

byRegion: {
    for site in active {
        (site.tags.region): {
            (site.code): site.location
        }
    }
}

notifications: {
    for _, route in routes
    for contact in fleet.contacts {
        let severity = contact.severity
        (route.topic): (severity): {
            (contact.name): {
                limit: route.levels[severity]
                via: contact.methods
            }
        }
    }
}

manifest: {
    revision: 1
    header: 'EST\x01'
    count: len(active)
    topics: list.SortStrings([for path, _ in routes {path}])
    descriptions: [
        for station in active {
            "\(station.code) · \(station.name)"
        },
    ]
    if count > 0 {
        first: active[0].code
    }
}
