struct Node {
    int count;
    Node* next;
};

int sum(const Node* node) {
    int total = 0;
    while (node) {
        total += node->count;
        node = node->next;
    }
    return total;
}
