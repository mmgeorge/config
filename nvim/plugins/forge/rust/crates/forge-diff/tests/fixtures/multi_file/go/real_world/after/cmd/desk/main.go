// Command desk replays a return, a missed pickup and a second checkout at
// the harbour branch. The daily log can be filtered by a member identifier.
package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"time"

	"example.org/harbour/circulation"
)

const (
	atlas circulation.TitleID = "maps-017"
	code  circulation.Barcode = "P-443"
)

func openBranch(clock circulation.Clock) (*circulation.Desk, error) {
	desk, err := circulation.New(circulation.StandardPolicy(), clock)
	if err != nil {
		return nil, err
	}
	for _, member := range []circulation.Member{
		{ID: "m01", Name: "Héloïse Martin", Contact: "heloise@example.org"},
		{ID: "m02", Name: "Jin Park", Contact: "jin@example.org"},
		{ID: "m03", Name: "João Silva", Contact: "joao@example.org"},
	} {
		if err := desk.Enroll(member); err != nil {
			return nil, err
		}
	}
	book := circulation.Title{
		ID:     atlas,
		Name:   "Estuaries of the North Sea",
		Author: "Nóra Berg",
	}
	if err := desk.Catalog(book); err != nil {
		return nil, err
	}
	if err := desk.Accession(atlas, code); err != nil {
		return nil, err
	}
	return desk, nil
}

func replay(ctx context.Context, out io.Writer, filters ...circulation.Filter) error {
	now := time.Date(2026, time.March, 2, 9, 0, 0, 0, time.UTC)
	desk, err := openBranch(circulation.ClockFunc(func() time.Time { return now }))
	if err != nil {
		return err
	}

	first, err := desk.Checkout("m01", code)
	if err != nil {
		return err
	}
	for _, id := range []circulation.MemberID{"m02", "m03"} {
		now = now.Add(time.Hour)
		if _, err := desk.Reserve(id, atlas); err != nil {
			return err
		}
	}
	if _, err := desk.Renew(first.Member, code); !errors.Is(err, circulation.ErrWaiting) {
		return fmt.Errorf("renewal should have been blocked by the queue: %v", err)
	}

	now = first.Due.Add(
		2 * time.Hour)
	receipt, err := desk.Return(code, true)
	if err != nil {
		return err
	}
	now = receipt.Returned.Add(24 * time.Hour)
	if err := desk.Restore(code); err != nil {
		return err
	}

	pickups := desk.Queue(atlas)
	if len(pickups) == 0 || !pickups[0].Ready() {
		return errors.New("restored copy has no pickup")
	}
	now = pickups[0].Until
	desk.Sweep()
	if _, err := desk.Checkout("m03", code); err != nil {
		return err
	}
	return circulation.WriteLog(ctx, out, desk.Drain(), filters...)
}

func main() {
	member := flag.String("member", "", "show only this member's notices")
	flag.Parse()
	var filters []circulation.Filter
	if *member != "" {
		filters = append(filters, circulation.ForMember(circulation.MemberID(*member)))
	}
	if err := replay(context.Background(), os.Stdout, filters...); err != nil {
		var record *circulation.RecordError
		if errors.As(err, &record) {
			fmt.Fprintln(os.Stderr, "Check the branch register for", record.Key)
		}
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}
}
