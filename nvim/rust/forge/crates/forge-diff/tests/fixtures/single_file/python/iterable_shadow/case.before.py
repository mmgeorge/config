def names(group):
    return [
        group.name
        for group in group
        if group.active
    ]
