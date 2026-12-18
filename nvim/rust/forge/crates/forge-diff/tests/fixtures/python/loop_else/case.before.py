def first_peak(samples):
    for sample in samples:
        if sample > 20:
            return sample
        else:
            return 0
