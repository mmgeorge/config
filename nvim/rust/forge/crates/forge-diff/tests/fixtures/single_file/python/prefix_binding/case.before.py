def bucket_names(prefix, paths):
    roots = {prefix for prefix, _, _ in paths}
    return {
        f"prefix={prefix}/{root}"
        for root in roots
    }
