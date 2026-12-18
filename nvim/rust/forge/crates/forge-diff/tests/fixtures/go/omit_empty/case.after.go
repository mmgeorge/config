package album

type Photo struct {
	Original  string `json:"original"`
	Thumbnail string `json:"thumbnail,omitempty"`
	Width     int    `json:"width"`
}
