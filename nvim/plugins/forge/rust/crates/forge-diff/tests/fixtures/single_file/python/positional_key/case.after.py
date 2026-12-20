def insert(key, /, **fields):
    return key, fields


def insert_many(rows):
    return [insert(key, **values) for key, values in rows]
