def broadcast(queue, lock, publish):
    with lock:
        batch = list(queue)
        queue.clear()
        publish(batch)
    return len(batch)
