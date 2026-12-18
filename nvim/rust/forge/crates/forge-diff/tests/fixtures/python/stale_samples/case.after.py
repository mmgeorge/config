def accepted_samples(rows, today):
    for row in rows:
        if not row.station.enabled:
            continue
        yield (today - row.date).days, row.value
