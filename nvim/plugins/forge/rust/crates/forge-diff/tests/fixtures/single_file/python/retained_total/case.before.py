def make_counter():
    total = 0

    def add(batch):
        nonlocal total
        total += sum(batch)
        return total

    def reset():
        total = 0

    return add, reset
