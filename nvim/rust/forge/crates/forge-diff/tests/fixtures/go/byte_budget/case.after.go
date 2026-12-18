package importfile

import "io"

func sections(source io.Reader) (io.Reader, io.Reader) {
	header := io.LimitReader(source, 4096)
	body := io.LimitReader(source, 65536)
	return header, body
}
