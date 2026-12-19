def write_batches(batches, output):
    for batch in batches:
        output.start(batch.name)
        for entry in batch.items:
            output.write(entry)
            output.finish()
