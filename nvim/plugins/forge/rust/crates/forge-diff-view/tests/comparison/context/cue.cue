package service
draft: {limit: 10}
release: {
    request: {
        method: "GET"
        region: "west"
        retries: 3
        cache: false
        limit: 75
    }
}
