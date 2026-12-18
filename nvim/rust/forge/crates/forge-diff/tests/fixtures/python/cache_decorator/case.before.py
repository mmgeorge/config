from functools import lru_cache
from pathlib import Path


def read_palette(path: Path):
    return path.read_text().splitlines()


def read_preview(path: Path):
    return path.read_text().splitlines()[:3]
