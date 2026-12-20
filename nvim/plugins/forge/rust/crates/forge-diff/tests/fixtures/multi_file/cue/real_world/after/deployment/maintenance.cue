package estuary

import "strings"

// Installers can add vendor-specific fields without changing the shared form.
_#WorkOrder: {
    technician!: string & !=""
    station!: #Code
    work!: string
    tools: *[] | [...string]
    ...
}

maintenance: {
    tickets: [=~"^pier-[0-9]+$"]: _#WorkOrder
    tickets: {
        "pier-017": {
            technician: "Ana"
            station: "BAY"
            work: "Check the tide sensor"
            tools: ["meter", "waders"]
            "vendor:connector": "M12"
        }
        "pier-018": {
            technician: "Ana"
            station: "HBR"
            work: "Check the rain sensor"
            tools: ["meter", "ladder", "safety line"]
            "vendor:firmware": "2.4.7"
        }
    }

    // Bind each task to the deployed site. Referencing an absent site is an error.
    sheets: {
        for ticket, task in tickets {
            let site = directory[task.station]
            (ticket): {
                title: "\(task.technician) · \(site.name)"
                work: task.work
                tools: strings.Join(task.tools, ", ")
                if !site.enabled {
                    status: "awaiting access"
                }
                if site.enabled {
                    verify: site.heartbeat
                }
            }
        }
    }

    byTechnician: {
        for ticket, task in tickets {
            (task.technician): (ticket): task.station
        }
    }

    labels: [Key=string]: {
        number: Key
        heading: sheets[Key].title
    }
    labels: {
        for ticket, _ in tickets {
            (ticket): {}
        }
    }
}
