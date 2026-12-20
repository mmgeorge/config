// Package estuary describes a shore station fleet and its relay assignments.
package estuary

import (
    "list"
    "strings"
)

#Code:         string & =~"^[A-Z]{3}$"
#Topic:        string & =~"^estuary/[a-z]{3}/[a-z-]+$"
#Interval:     int & >=1 & <=3600
#Reading:      "tide" | "rain" | "wind" | "salinity"
#Severity:     "warning" | "critical"
#Notification: "mail" | "pager" | "radio" | "sms"

#Route: {
    station!: #Code @json(station)
    topic!: #Topic
    transport!: #Network | #Radio
    interval!: #Interval
    levels!: #Levels
    unit!: string
}

#Identity: {
    code!: #Code
    name!: string & strings.MinRunes(2)
    aliases: *[] | [...string]
}

#Coordinates: {
    latitude!:  number & >=-90 & <=90
    longitude!: number & >=-180 & <=180
}

#Levels: {
    warning!:  number & >0
    critical!: number & >warning
    reset:     *0 | (number & >=0 & <warning)
}

#Probe: {
    kind!: #Reading
    enabled: *true | bool
    interval: *60 | #Interval
    levels!: #Levels
    calibration?: {
        offset: *0 | number
        scale:  *1 | (number & >0)
        date!:  string & =~#"^\d{4}-\d{2}-\d{2}$"#
    }
    if kind == "tide" {
        unit: "m"
        interval: <=300
    }
    if kind == "wind" {
        unit: "m/s"
        interval: <=60
    }
    if kind == "rain" {unit: "mm/h"}
    if kind == "salinity" {unit: "PSU"}
}

#Radio: {
    mode: "radio"
    channel!: int & >=1 & <=16
    retry: *3 | (int & >=0 & <=8)
}

#Network: {
    mode: "network"
    host!: string & =~#"^[a-z0-9.-]+\.example$"#
    port: *8883 | (int & >=1 & <=65535)
    tls: true
}

#Station: S={
    #Identity
    location!: #Coordinates
    enabled: *true | bool
    transport!: #Radio | #Network
    levels!: #Levels
    probes!: [#Probe, ...#Probe]
    tags: [string]: string
    notes?: string
    "maintenance-window"?: [string, string]
    if enabled {
        topic: "estuary/\(strings.ToLower(S.code))/status" & #Topic
    }
}

#Recipient: {
    name!: string
    severity: *"critical" | #Severity
    methods!: [#Notification, ...#Notification] & list.UniqueItems()
}

#Fleet: {
    stations!: [#Station, ...#Station]
    contacts!: [#Recipient, ...#Recipient]
    _codes: [for station in stations {station.code}] & list.UniqueItems()
    for station in stations {
        let kinds = [for probe in station.probes {probe.kind}]
        _probeNames: {
            (station.code): kinds & list.UniqueItems()
        }
    }
}
