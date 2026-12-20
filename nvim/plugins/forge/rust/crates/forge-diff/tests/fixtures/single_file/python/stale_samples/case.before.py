def accepted_samples(rows, today):
    for row in rows:
        if row.date < today:
            continue
        if not row.station.enabled:
            continue
        yield (today - row.date).days, row.value
