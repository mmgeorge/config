package circulation

import (
	"cmp"
	"fmt"
	"slices"
	"time"
)

func orderedKeys[K cmp.Ordered, V any](records map[K]V) []K {
	keys := make([]K, 0, len(records))
	for key := range records {
		keys = append(keys, key)
	}
	slices.Sort(keys)
	return keys
}

// Reserve queues one request per member and title. Failed duplicates preserve
// the original place in line and the original pickup deadline.
func (d *Desk) Reserve(member MemberID, title TitleID) (Hold, error) {
	d.mu.Lock()
	defer d.mu.Unlock()
	if _, err := lookup(d.members, "member", member); err != nil {
		return Hold{}, err
	}
	if _, err := lookup(d.titles, "title", title); err != nil {
		return Hold{}, err
	}
	now := d.clock.Now()
	d.allocate(title, now)
	for _, hold := range d.queues[title] {
		if hold.Member == member {
			return hold, fmt.Errorf("%w: hold %d", ErrDuplicate, hold.ID)
		}
	}
	for _, loan := range d.loans {
		if loan.Member == member && d.copies[loan.Barcode].Title == title {
			return Hold{}, fmt.Errorf("%w: already on loan", ErrDuplicate)
		}
	}

	d.nextID++
	hold := Hold{ID: d.nextID, Member: member, Title: title, PlacedAt: now}
	d.queues[title] = append(d.queues[title], hold)
	d.allocate(title, now)
	queue := d.queues[title]
	return queue[len(queue)-1], nil
}

func (d *Desk) Cancel(member MemberID, title TitleID) error {
	d.mu.Lock()
	defer d.mu.Unlock()
	now := d.clock.Now()
	d.allocate(title, now)
	for index, hold := range d.queues[title] {
		if hold.Member == member {
			d.removeHold(title, index)
			d.allocate(title, now)
			return nil
		}
	}
	return fmt.Errorf("%w: hold for %s on %s", ErrUnknown, member, title)
}

func (d *Desk) removeHold(title TitleID, index int) {
	queue := d.queues[title]
	hold := queue[index]
	if hold.Ready() {
		item := d.copies[hold.Barcode]
		item.State = Available
		d.copies[item.Barcode] = item
	}
	if len(queue) == 1 {
		delete(d.queues, title)
	} else {
		d.queues[title] = slices.Delete(queue, index, index+1)
	}
}

// allocate expires old offers before considering any newly returned copies.
// Barcode order breaks ties when several copies become available together.
func (d *Desk) allocate(title TitleID, now time.Time) {
	queue := d.queues[title]
	for index := len(queue) - 1; index >= 0; index-- {
		hold := queue[index]
		if hold.Expired(now) {
			d.notices = append(d.notices, Lapsed{Hold: hold, CheckedAt: now})
			d.removeHold(title, index)
		}
	}
	queue = d.queues[title]
	if len(queue) == 0 {
		return
	}

	shelf := d.availableCopies(title)
	for index := range queue {
		if len(shelf) == 0 {
			break
		}
		if queue[index].Ready() {
			continue
		}
		code := shelf[0]
		shelf = shelf[1:]
		item := d.copies[code]
		item.State = Reserved
		d.copies[code] = item
		queue[index].Barcode = code
		queue[index].Until = now.Add(d.policy.PickupPeriod)
		d.notices = append(d.notices, Offered{Hold: queue[index], CreatedAt: now})
	}
}

func (d *Desk) availableCopies(title TitleID) []Barcode {
	var shelf []Barcode
	for code, item := range d.copies {
		if item.Title == title && item.State == Available {
			shelf = append(shelf, code)
		}
	}
	slices.Sort(shelf)
	return shelf
}

// Queue returns a stable snapshot after bringing the title up to date.
func (d *Desk) Queue(title TitleID) []Hold {
	d.mu.Lock()
	defer d.mu.Unlock()
	d.allocate(title, d.clock.Now())
	return slices.Clone(d.queues[title])
}

// Sweep processes unattended reservations even when nobody scans a book.
func (d *Desk) Sweep() {
	d.mu.Lock()
	defer d.mu.Unlock()
	now := d.clock.Now()
	for _, title := range orderedKeys(d.queues) {
		d.allocate(title, now)
	}
}
