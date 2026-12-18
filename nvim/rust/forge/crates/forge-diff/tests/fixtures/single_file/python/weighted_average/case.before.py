def weighted_mean(values, weights):
    total = sum(weights)
    if not total:
        return None
    score = sum(x * w for x, w in zip(values, weights))
    return round(score / total, 2)
