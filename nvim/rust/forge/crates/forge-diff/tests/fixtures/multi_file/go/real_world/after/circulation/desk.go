package circulation

import (
	"errors"
	"fmt"
	"sync"
	"time"
)

type Clock interface {
	Now() time.Time
}

type ClockFunc func() time.Time

func (clock ClockFunc) Now() time.Time { return clock() }

// Desk serializes each transaction, including any pickup offers it creates.
// Callers receive values so they cannot mutate a reservation behind the desk.
type Desk struct {
	mu      sync.Mutex
	policy  Policy
	clock   Clock
	titles  map[TitleID]Title
	members map[MemberID]Member
	copies  map[Barcode]Copy
	loans   map[Barcode]Loan
	queues  map[TitleID][]Hold
	nextID  HoldID
	notices []Notice
}

func New(policy Policy, clock Clock) (*Desk, error) {
	if err := policy.validate(); err != nil {
		return nil, err
	}
	if clock == nil {
		clock = ClockFunc(time.Now)
	}
	return &Desk{
		policy:  policy,
		clock:   clock,
		titles:  make(map[TitleID]Title),
		members: make(map[MemberID]Member),
		copies:  make(map[Barcode]Copy),
		loans:   make(map[Barcode]Loan),
		queues:  make(map[TitleID][]Hold),
	}, nil
}

// Drain transfers ownership of the completed batch. Future scans append to
// a new slice while the previous batch is being printed.
func (d *Desk) Drain() []Notice {
	d.mu.Lock()
	defer d.mu.Unlock()
	batch := d.notices
	d.notices = nil
	return batch
}

func (d *Desk) Enroll(member Member) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if member.Name == "" || member.Contact == "" {
		return errors.New("member requires a name and contact")
	}
	return register(d.members, "member", member.ID, member)
}

func (d *Desk) Catalog(title Title) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if title.Name == "" {
		return errors.New("title requires a display name")
	}
	return register(d.titles, "title", title.ID, title)
}

func (d *Desk) Accession(title TitleID, code Barcode) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	if _, err := lookup(d.titles, "title", title); err != nil {
		return err
	}
	item := Copy{Barcode: code, Title: title, State: Available}
	if err := register(d.copies, "barcode", code, item); err != nil {
		return err
	}
	d.allocate(title, d.clock.Now())
	return nil
}

func (d *Desk) Checkout(member MemberID, code Barcode) (Loan, error) {
	d.mu.Lock()
	defer d.mu.Unlock()

	if _, err := lookup(d.members, "member", member); err != nil {
		return Loan{}, err
	}
	item, err := lookup(d.copies, "barcode", code)
	if err != nil {
		return Loan{}, err
	}

	now := d.clock.Now()
	d.allocate(item.Title, now)
	item = d.copies[code]

	count := 0
	for _, loan := range d.loans {
		if loan.Member != member {
			continue
		}
		if d.copies[loan.Barcode].Title == item.Title {
			return Loan{}, fmt.Errorf("%w: already borrowed this title", ErrDuplicate)
		}
		count++
	}
	if count >= d.policy.MaxLoans {
		return Loan{}, ErrLoanLimit
	}

	queue := d.queues[item.Title]
	position := -1
	for i, hold := range queue {
		if hold.Member == member {
			position = i
			break
		}
	}
	if position >= 0 {
		if queue[position].Barcode != code {
			return Loan{}, ErrUnavailable
		}
		d.removeHold(item.Title, position)
	} else if item.State != Available {
		return Loan{}, ErrUnavailable
	}

	loan := Loan{
		Barcode:  code,
		Member:   member,
		Borrowed: now,
		Due:      now.Add(d.policy.LoanPeriod),
	}
	item.State = CheckedOut
	d.copies[code], d.loans[code] = item, loan
	return loan, nil
}

func (d *Desk) Renew(member MemberID, code Barcode) (Loan, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	loan, ok := d.loans[code]
	if !ok || loan.Member != member {
		return Loan{}, ErrNotBorrowed
	}
	title := d.copies[code].Title
	now := d.clock.Now()
	d.allocate(title, now)
	for _, hold := range d.queues[title] {
		if !hold.Ready() {
			return Loan{}, ErrWaiting
		}
	}
	if loan.Renewals >= d.policy.MaxRenewals {
		return Loan{}, ErrRenewalLimit
	}
	if !now.Before(loan.Due) {
		return Loan{}, errors.New("overdue loan must be returned")
	}
	loan.Renewals++
	loan.Due = loan.Due.Add(d.policy.LoanPeriod)
	d.loans[code] = loan
	return loan, nil
}

func (d *Desk) Return(code Barcode, damaged bool) (Receipt, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	loan, ok := d.loans[code]
	if !ok {
		return Receipt{}, ErrNotBorrowed
	}
	receipt := Receipt{Loan: loan, Returned: d.clock.Now(), Damaged: damaged}
	delete(d.loans, code)
	item := d.copies[code]
	if damaged {
		item.State = InRepair
	} else {
		item.State = Available
	}
	d.copies[code] = item
	d.allocate(item.Title, receipt.Returned)
	return receipt, nil
}

func (d *Desk) Restore(code Barcode) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	item, err := lookup(d.copies, "barcode", code)
	if err != nil {
		return err
	}
	if item.State != InRepair {
		return fmt.Errorf("cannot release %s from %s", code, item.State)
	}
	item.State = Available
	d.copies[code] = item
	d.allocate(item.Title, d.clock.Now())
	return nil
}
