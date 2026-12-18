package rollout

steps: [
    {name: "prepare", retries: 2},
    {name: "verify", retries: 1},
    {name: "notify", retries: 1},
    {name: "archive", retries: 2},
]
