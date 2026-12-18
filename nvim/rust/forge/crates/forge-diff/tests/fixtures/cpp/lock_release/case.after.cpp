#include <mutex>
#include <vector>

class Inbox {
    std::mutex gate;
    std::vector<int> pending;
public:
    void submit(int ticket) {
        std::lock_guard lock(gate);
        pending.push_back(ticket);
    }
};
