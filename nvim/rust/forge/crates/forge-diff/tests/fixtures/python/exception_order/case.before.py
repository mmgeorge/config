def read_caption(path):
    try:
        return path.read_text(encoding="utf-8")
    except OSError as error:
        return f"Unavailable ({error.errno})"
    except FileNotFoundError:
        return "Untitled"
