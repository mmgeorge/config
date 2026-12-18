package estuary

import "strings"

#Limits: {
    warning:  number & >0
    critical: number & >warning
}

#Gauge: {
    code:     string & =~"^[A-Z]{3}$"
    name:     string & !=""
    interval: int & >=1 & <=60
    sensors:  [...("wind" | "tide" | "rain")]
    levels: #Limits
    enabled: *true | bool
    if enabled {
        topic: "estuary/\(strings.ToLower(code))"
    }
}

gauges: [...#Gauge]
gauges: [
    {
        code: "BAY"
        name: "Baie d’Été"
        interval: 5
        sensors: ["wind", "tide"]
        levels: {warning: 1.8, critical: 2.4}
    },
    {
        code: "HBR"
        name: "Hafenstraße"
        interval: 10
        sensors: ["rain", "tide"]
        levels: {warning: 2.1, critical: 2.9}
    },
    {
        code: "ISL"
        name: "Île du Nord"
        interval: 15
        sensors: ["wind"]
        levels: {warning: 1.5, critical: 2.2}
        enabled: false
    },
]

subscriptions: {
    for gauge in gauges if gauge.enabled {
        "\(gauge.code)": {
            topic: gauge.topic
            seconds: gauge.interval * 60
        }
    }
}
