package api

type (
	Store[T any] struct {
		Key, Value T
		hidden     int
	}
	Reader interface{ Read() error }
	Alias  = string
)

const (
	A, B = 1, 2
)

func (s *Store[T]) Get() T { return s.Value }
func hidden()              {}

var _ interface{ Get() string } = (*Store[string])(nil)
