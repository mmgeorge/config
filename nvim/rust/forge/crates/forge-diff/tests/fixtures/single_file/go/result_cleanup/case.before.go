package stream

import "io"

func load(input io.ReadCloser) (body []byte, err error) {
	defer func() {
		if closeErr := input.Close(); err == nil {
			_ = closeErr
		}
	}()
	body, err = io.ReadAll(input)
	return
}
