package estuary

// The harbour and the bay share an operations desk. Each station has its
// own surge limits, while the individual probes have local trigger levels.
fleet: #Fleet
fleet: stations: [
    {
        code: "BAY"
        name: "Baie d’Été"
        aliases: [
            "South Pier",
            "Jetée du Sud",
        ]
        location: {
            latitude:  46.201
            longitude: -1.28
        }
        transport: {mode: "radio", channel: 7}
        levels: {warning: 1.8, critical: 2.4, reset: 1.5}
        probes: [
            {
                kind: "tide"
                interval: 30
                levels: {warning: 1.7, critical: 2.3}
                calibration: {date: "2026-04-10", offset: 0.015}
            },
            {
                kind: "wind"
                interval: 15
                levels: {warning: 14, critical: 21, reset: 9}
            },
        ]
        tags: {region: "south", owner: "port", access: "boat"}
        "maintenance-window": ["02:00", "03:30"]
        notes: """
            Inspect the cable after every spring tide.
            Use the blue gate on the eastern jetty.
            """
    },
    {
        code: "HBR"
        name: "Hafenstraße"
        aliases: ["North Pier"]
        location: {latitude: 53.50, longitude: 9.91}
        transport: {
            mode: "network"
            host: "hbr.relay.example"
            port: 8883
        }
        levels: {
            warning:  2.1
            critical: 2.9
            reset:    1.6
        }
        probes: [
            {
                kind: "rain"
                interval: 120
                levels: {warning: 15, critical: 30}
            },
            {
                kind: "tide"
                interval: 30
                levels: {warning: 2.0, critical: 2.7}
                calibration: {date: "2026-04-11", scale: 1.01}
            },
        ]
        tags: {region: "north", owner: "port", access: "road"}
        "maintenance-window": ["02:00", "03:30"]
    },
    {
        code: "ISL"
        name: "Île des Pins"
        enabled: false
        location: {latitude: 46.24, longitude: -1.31}
        transport: {mode: "radio", channel: 9, retry: 1}
        levels: {warning: 1.5, critical: 2.2}
        probes: [
            {kind: "wind", levels: {warning: 12, critical: 20}},
            {kind: "salinity", levels: {warning: 32, critical: 36}},
        ]
        tags: {region: "south", owner: "trust"}
        notes: "Replace the antenna before restoring service."
    },
]

fleet: contacts: [
    {name: "Duty officer", methods: ["pager", "radio"]},
    {name: "Weather desk", severity: "warning", methods: ["mail"]},
]
