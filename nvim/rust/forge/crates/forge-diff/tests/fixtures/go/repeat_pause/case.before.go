package retry

import "time"

func probe(retry func(), pause time.Duration) {
	time.Sleep(pause)
	time.Sleep(pause)
	retry()
	time.Sleep(pause)
}
