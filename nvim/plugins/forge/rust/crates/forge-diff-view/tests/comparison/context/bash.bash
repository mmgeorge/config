preview() { echo 0; }
report() {
    local count=$1
    local total=$2
    (( total )) || return 1
    local score=$((count * 100 / total))
    (( score >= 75 )) && echo pass
}
