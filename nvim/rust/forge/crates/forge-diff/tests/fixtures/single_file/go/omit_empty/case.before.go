package album

type Photo struct {
	Original  string `json:"original"`
	Thumbnail string `json:"thumbnail"`
	Width     int    `json:"width"`
}
