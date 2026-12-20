def slug(title):
    return title.replace(" ", "-")


def canonical(value):
    return value.strip().lower()
