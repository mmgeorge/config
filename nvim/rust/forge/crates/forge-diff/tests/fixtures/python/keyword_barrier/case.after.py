def crop(frame, size, *, pad=False):
    width, height = size
    if pad:
        frame = frame.expand(width, height)
    return frame.crop((0, 0, width, height))
