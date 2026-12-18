package dive

func accepted(depth int) bool {
	return inRange(depth)
}

func inRange(depth int) bool {
	return depth >= 0 && depth <= 120
}
