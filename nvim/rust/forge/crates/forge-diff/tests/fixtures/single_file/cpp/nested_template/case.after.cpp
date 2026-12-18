#include <algorithm>
int allowance(int seats) {
    return seats + 20;
}

int reserved(int open, int held) {
    return std::max<int>(open, held) + held;
}
