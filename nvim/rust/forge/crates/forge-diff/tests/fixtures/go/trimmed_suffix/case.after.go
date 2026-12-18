package naming

import "strings"

func slug(path string) string {
	path = strings.TrimPrefix(path, "draft-")
	return strings.ToLower(path)
}
