// Package circulation runs a single branch's lending desk. Reservations belong
// to titles. A pickup becomes a loan only after the patron scans that copy.
package circulation

import (
	"errors"
	"fmt"
	"strings"
	"time"
)

type (
	TitleID  string
	Barcode  string
	MemberID string
	HoldID   uint64
)

type Contact = string

type CopyState uint8

const (
	Available CopyState = iota
	Reserved
	CheckedOut
	InRepair
)

func (state CopyState) String() string {
	switch state {
	case Available:
		return "on shelf"
	case Reserved:
		return "awaiting pickup"
	case CheckedOut:
		return "on loan"
	case InRepair:
		return "in repair"
	default:
		return fmt.Sprintf("unknown state %d", state)
	}
}

type Title struct {
	ID     TitleID `json:"id"`
	Name   string  `json:"name"`
	Author string  `json:"author,omitempty"`
}

func (title Title) String() string {
	if title.Author == "" {
		return title.Name
	}
	return title.Name + " — " + title.Author
}

type Member struct {
	ID      MemberID
	Name    string
	Contact Contact
}

func (member Member) String() string {
	return fmt.Sprintf("%s (%s)", member.Name, member.ID)
}

type Copy struct {
	Barcode Barcode
	Title   TitleID
	State   CopyState
}

type Hold struct {
	ID       HoldID
	Title    TitleID
	Member   MemberID
	PlacedAt time.Time
	Barcode  Barcode
	Until    time.Time
}

func (hold Hold) Ready() bool { return hold.Barcode != "" }

func (hold Hold) Expired(now time.Time) bool {
	return hold.Ready() && !now.Before(hold.Until)
}

type Loan struct {
	Barcode  Barcode
	Member   MemberID
	Borrowed time.Time
	Due      time.Time
	Renewals int
}

func (loan Loan) Overdue(now time.Time) bool {
	return !now.Before(loan.Due)
}

// A receipt retains the actual checkout and return times even after the same
// copy leaves the desk on another loan.
type Receipt struct {
	Loan
	Returned time.Time
	Damaged  bool
}

func (receipt Receipt) LateBy() time.Duration {
	return max(0, receipt.Returned.Sub(receipt.Due))
}

type Policy struct {
	LoanPeriod   time.Duration
	PickupPeriod time.Duration
	MaxLoans     int
	MaxRenewals  int
}

func StandardPolicy() Policy {
	return Policy{
		LoanPeriod:   21 * 24 * time.Hour,
		PickupPeriod: 72 * time.Hour,
		MaxLoans:     8,
		MaxRenewals:  2,
	}
}

func (p Policy) validate() error {
	switch {
	case p.LoanPeriod <= 0 || p.PickupPeriod <= 0:
		return errors.New("loan and pickup periods must be positive")
	case p.MaxLoans < 1 || p.MaxRenewals < 0:
		return errors.New("invalid borrowing limits")
	default:
		return nil
	}
}

var (
	ErrUnknown      = errors.New("unknown record")
	ErrDuplicate    = errors.New("duplicate record")
	ErrUnavailable  = errors.New("copy unavailable")
	ErrLoanLimit    = errors.New("loan limit reached")
	ErrRenewalLimit = errors.New("renewal limit reached")
	ErrWaiting      = errors.New("another reader is waiting")
	ErrNotBorrowed  = errors.New("copy has no active loan")
)

type RecordError struct {
	Kind string
	Key  string
	Err  error
}

func (e *RecordError) Error() string {
	return fmt.Sprintf("%s %q: %v", e.Kind, e.Key, e.Err)
}

func (e *RecordError) Unwrap() error { return e.Err }

func lookup[K ~string, V any](records map[K]V, kind string, key K) (V, error) {
	value, ok := records[key]
	if !ok {
		return value, &RecordError{Kind: kind, Key: string(key), Err: ErrUnknown}
	}
	return value, nil
}

func register[K ~string, V any](records map[K]V, kind string, key K, value V) error {
	if strings.TrimSpace(string(key)) == "" {
		return fmt.Errorf("%s requires a nonempty identifier", kind)
	}
	if _, ok := records[key]; ok {
		return &RecordError{Kind: kind, Key: string(key), Err: ErrDuplicate}
	}
	records[key] = value
	return nil
}
