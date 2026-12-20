preview() { print 0 }
report() {
    integer hits=$1
    integer total=$2
    (( total )) || return 1
    integer percent=$((hits * 100 / total))
    (( percent >= 75 )) && print pass
}
