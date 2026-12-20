package quote

func latest(cached int, fetch func() int, stale bool) (price int) {
	price = cached
	if stale {
		price := fetch()
		if price < 0 {
			return cached
		}
	}
	return
}
