package estuary

import (
    "list"
    str "strings"
)

// External labels remain stable across station renames.
let namespace = "estuary"
let onlineStations = [for station in fleet.stations if station.enabled {station}]

routes: [#Topic]: #Route
routes: {
    for site in onlineStations
    for probe in site.probes
    if probe.enabled {
        let address = "\(namespace)/\(str.ToLower(site.code))/\(probe.kind)"
        (address): {
            station: site.code
            topic: address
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

byRegion: {
    for site in onlineStations {
        (site.tags.region): {
            (site.code): site.location
        }
    }
}

manifest: {
    revision: 2
    header: 'EST\x01'
    count: len(onlineStations)
    topics: list.SortStrings([for path, _ in routes {path}])
    descriptions: [
        for station in onlineStations {
            "\(station.code) · \(station.name)"
        },
    ]
    if count > 0 {
        first: onlineStations[0].code
    }
}
