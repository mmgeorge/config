package queue

import "context"

func next(ctx context.Context, events <-chan string) (string, bool) {
	select {
	case <-ctx.Done():
		return "", false
	case event, ok := <-events:
		return event, ok
	}
}
