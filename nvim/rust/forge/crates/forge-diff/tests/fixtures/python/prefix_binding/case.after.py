def bucket_names(namespace, paths):
    roots = {prefix for prefix, _, _ in paths}
    return {
        f"prefix={namespace}/{root}"
        for root in roots
    }
