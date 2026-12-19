def names(groups):
    return [
        group.name
        for group in groups
        if group.active
    ]
