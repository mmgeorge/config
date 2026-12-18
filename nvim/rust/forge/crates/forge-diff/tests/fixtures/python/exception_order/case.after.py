def read_caption(path):
    try:
        return path.read_text(encoding="utf-8")
    except FileNotFoundError:
        return "Untitled"
    except OSError as error:
        return f"Unavailable ({error.errno})"
