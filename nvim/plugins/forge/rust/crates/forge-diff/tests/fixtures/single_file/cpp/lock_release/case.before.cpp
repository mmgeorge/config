#include <mutex>
#include <vector>

class Inbox {
    std::mutex gate;
    std::vector<int> pending;
public:
    void submit(int ticket) {
        std::unique_lock lock(gate);
        pending.push_back(ticket);
        lock.unlock();
    }
};
