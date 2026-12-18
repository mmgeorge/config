import json


def pack_messages(messages):
    for message in messages:
        yield json.dumps(message, ensure_ascii=False, separators=(",", ":"))


def pack_key(key):
    return json.dumps(key, ensure_ascii=True)
