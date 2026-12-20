package telemetry

#Reporter: {
    name: string
    metrics?: {
        interval: int & >0
        format: "prometheus" | "json"
    }
}
