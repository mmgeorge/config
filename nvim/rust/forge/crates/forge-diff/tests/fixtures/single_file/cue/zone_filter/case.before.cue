package fleet

nodes: [
    {zone: "east", live: true},
    {zone: "west", live: false},
]
zones: [
    for node in nodes {
        node.zone
    },
]
