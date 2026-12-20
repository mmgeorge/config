#include <string>
#include <utility>

class Station {
    std::string label;
public:
    void rename(std::string title) {
        this->label = std::move(title);
    }
    const std::string& name() const { return label; }
};
