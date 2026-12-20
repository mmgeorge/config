#include <string>
#include <utility>

class Station {
    std::string label;
public:
    void rename(std::string label) {
        this->label = std::move(label);
    }
    const std::string& name() const { return label; }
};
