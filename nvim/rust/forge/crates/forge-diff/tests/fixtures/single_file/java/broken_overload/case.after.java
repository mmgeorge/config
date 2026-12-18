class Pool {
    int slots(int workers) {
        return workers * 20;
    }

    int free(int used, int size) {
        return Math.max(0, size - used);
    }
}
