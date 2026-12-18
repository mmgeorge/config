# Parcel Yard

Parcel Yard is a synthetic Node.js backend for a carrier that stores goods, reserves warehouse capacity and ships prepaid orders. It uses a fixed demo clock and an in-memory catalog. Restart the process to reset orders, stock and slots.

Run `npm start` with Node.js 24 or newer. The HTTP service listens on `127.0.0.1:3175`. Node runs the TypeScript directly. The development dependencies provide an optional `npm run typecheck` command.

## Try an order

Send this JSON to `POST /quotes` to see a quote. Send the same object under `order` in a `POST /orders` request with a unique string `key` to reserve stock and capacity.

```json
{
  "tier": "member",
  "zone": "metro",
  "service": "priority",
  "coupon": "WINTER10",
  "deliverBy": "2026-12-18",
  "allowSplit": true,
  "preference": "earliest",
  "lines": [
    { "sku": "MAP", "quantity": 2 },
    { "sku": "LANTERN", "quantity": 1 }
  ]
}
```

Use the returned order ID in the order routes. Amounts are in integer cents. Set `preference` to `consolidated` to prioritize fewer parcels, or `shortest` to prioritize carrier mileage. All ranking policies respect the delivery deadline and the carrier's weight and chilled capacity.

| Route | Effect |
| --- | --- |
| `POST /capacity` | List available pickup windows and supported lines |
| `GET /operations` | Read pending manifests and daily lifecycle totals |
| `GET /health` | Read the service name and fixed demo time |
| `GET /orders/<id>` | Read the order and expire its hold if due |
| `GET /orders/<id>/events` | Read the lifecycle and refund events |
| `POST /orders/<id>/dispatch` | Dispatch stock from its assigned warehouses |
| `POST /orders/<id>/deliver` | Record delivery |
| `POST /orders/<id>/returns` | Refund a quantity from a delivered order |
| `POST /orders/<id>/cancel` | Release stock and slots for a reserved order |

Dispatch and delivery accept an optional `warehouse` query parameter. For a split order, `POST /orders/<id>/dispatch?warehouse=ridge` dispatches the Ridge parcel and records its tracking number. A batch without a warehouse applies to all eligible parcels. Delivery accepts an individual warehouse while other parcels are still waiting.

A return body includes `sku`, `quantity` and a `reason` of `unwanted`, `damaged` or `incorrect`. Supply `now` in checkout and return bodies or in the query string for other order routes to advance the clock. Use UTC ISO strings with milliseconds, such as `2026-12-15T09:05:00.000Z`.

A keyed return batch accepts `{ "key": "refund-1", "lines": [{ "sku": "MAP", "quantity": 1, "reason": "incorrect" }] }`. Reusing a key with the same batch replays the receipts. A request with an invalid line leaves the full batch unsettled.

`GET /operations?from=2026-12-15&through=2026-12-19&warehouse=harbor` reports the Harbor manifest and network-wide daily totals. Date bounds are inclusive. The report groups manifests by pickup date and cutoff.

## Design patterns

The freight factory chooses an economy or priority quote strategy. The planner evaluates single-warehouse and split-warehouse strategies against the same candidate windows. The promotion book runs offer objects that capture campaign terms in closures. Return policies set deadlines and fees by reason.

The planner backtracks across combinations of pickup windows and shipment quantities when a scarce or chilled line blocks a tentative packing. A checkout scope uses `Symbol.dispose` to release an unpublished hold. Dispatch waits for carrier acknowledgements and uses `Symbol.asyncDispose` to settle the remaining requests when the batch scope closes.

The order service coordinates these policies. A journal owns lifecycle events, a refund ledger tracks idempotency keys, and an operations reporter builds a view from the current orders and journal.

Send the quote body to `POST /capacity` for a breakdown of remaining departures by date and facility, along with the requested SKUs each facility can fill individually.

## Diff fixture

The baseline includes repeated cutoff records, short response handlers, nested planning loops, classes that implement shared interfaces, and callback closures that capture campaign rules. Comparing a policy revision against the baseline exercises both isolated value changes and longer replacements.
