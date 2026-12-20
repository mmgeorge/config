from functools import lru_cache
from pathlib import Path


@lru_cache(maxsize=64)
def read_palette(path: Path):
    return path.read_text().splitlines()


def read_preview(path: Path):
    return path.read_text().splitlines()[:3]
