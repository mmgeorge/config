package circulation

import (
	"context"
	"fmt"
	"io"
	"time"
)

// Notice values describe historical transitions, including offers that may
// already have expired by the time the branch closes its daily log.
type Notice interface {
	Reservation() Hold
	When() time.Time
}

type Offered struct {
	Hold
	CreatedAt time.Time
}

func (offer Offered) Reservation() Hold { return offer.Hold }
func (offer Offered) When() time.Time   { return offer.CreatedAt }

type Lapsed struct {
	Hold
	CheckedAt time.Time
}

func (expiry Lapsed) Reservation() Hold { return expiry.Hold }
func (expiry Lapsed) When() time.Time   { return expiry.CheckedAt }

// Drain transfers ownership of the completed batch. Future scans append to
// a new slice while the previous batch is being printed.
func (d *Desk) Drain() []Notice {
	d.mu.Lock()
	defer d.mu.Unlock()
	batch := d.notices
	d.notices = nil
	return batch
}

type LogEntry struct {
	Time    time.Time
	Hold    HoldID
	Title   TitleID
	Member  MemberID
	Message string
}

func describe(notice Notice) LogEntry {
	hold := notice.Reservation()
	entry := LogEntry{
		Time:   notice.When(),
		Hold:   hold.ID,
		Title:  hold.Title,
		Member: hold.Member,
	}
	switch change := notice.(type) {
	case Offered:
		entry.Message = fmt.Sprintf("collect %s by %s", change.Barcode, change.Until.Format(time.RFC3339))
	case Lapsed:
		entry.Message = fmt.Sprintf("released %s after pickup deadline", change.Barcode)
	default:
		entry.Message = "reservation updated"
	}
	return entry
}

type Filter func(LogEntry) bool

// Entries applies every filter in order and closes the stream on cancellation.
// Consumers stopping early must cancel the context.
func Entries(ctx context.Context, batch []Notice, filters ...Filter) <-chan LogEntry {
	out := make(chan LogEntry)
	go func() {
		defer close(out)
	next:
		for _, notice := range batch {
			entry := describe(notice)
			for _, accept := range filters {
				if !accept(entry) {
					continue next
				}
			}
			select {
			case out <- entry:
			case <-ctx.Done():
				return
			}
		}
	}()
	return out
}

func ForMember(id MemberID) Filter {
	return func(entry LogEntry) bool { return entry.Member == id }
}

func WriteLog(ctx context.Context, writer io.Writer, batch []Notice, filters ...Filter) error {
	stream, cancel := context.WithCancel(ctx)
	defer cancel()
	for entry := range Entries(stream, batch, filters...) {
		if _, err := fmt.Fprintf(writer, "%s  #%d  %s  %s  %s\n",
			entry.Time.Format(time.RFC3339), entry.Hold, entry.Title, entry.Member, entry.Message,
		); err != nil {
			return err
		}
	}
	return ctx.Err()
}
