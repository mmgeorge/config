from functools import lru_cache, wraps


def audit(read):
    @wraps(read)
    def logged(path):
        print(path)
        return read(path)
    return logged


@audit
@lru_cache(maxsize=32)
def load(path):
    return path.read_text()
