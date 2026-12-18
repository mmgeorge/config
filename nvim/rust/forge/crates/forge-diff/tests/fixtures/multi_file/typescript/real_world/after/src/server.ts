import { createServer } from "node:http"
import type { IncomingMessage, ServerResponse } from "node:http"
import { createDemoService, demoDate } from "./fixtures.ts"
import { OrderError } from "./model.ts"
import { RequestDecoder } from "./request.ts"
import { CarrierCalendar } from "./calendar.ts"
import { JsonHttp } from "./http-response.ts"

const orders = createDemoService()
const port = 3175
const server = createServer((request, response) => {
  void ParcelYardHttp.route(request, response).catch((failure: unknown) => {
    if (failure instanceof OrderError) {
      JsonHttp.send(response, failure.status, failure.problem())
      return
    }
    console.error(failure)
    JsonHttp.send(response, 500, { code: "unexpected_error" })
  })
})
server.listen(port, "127.0.0.1", () => {
  console.log(`Parcel Yard is listening on http://127.0.0.1:${port}`)
})

/** Route HTTP requests to the shared demo order service. */
class ParcelYardHttp {
  /** Dispatch one request after validating route-specific input. */
  static async route(request: IncomingMessage, response: ServerResponse): Promise<void> {
    const url = new URL(request.url ?? "/", "http://localhost")
    const method = request.method
    if (method === "GET" && url.pathname === "/health") {
      JsonHttp.send(response, 200, { service: "parcel-yard", date: new Date(demoDate).toISOString() })
      return
    }
    if (method === "GET" && url.pathname === "/operations") {
      const now = RequestDecoder.parseTime(url.searchParams.get("now") ?? undefined, demoDate)
      const window = RequestDecoder.parseReport(url.searchParams, CarrierCalendar.dateKey(now))
      JsonHttp.send(response, 200, orders.report(window, now))
      return
    }
    if (method === "POST" && url.pathname === "/quotes") {
      const order = RequestDecoder.parseOrder(await JsonHttp.read(request))
      JsonHttp.send(response, 200, orders.quote(order))
      return
    }
    if (method === "POST" && url.pathname === "/capacity") {
      const order = RequestDecoder.parseOrder(await JsonHttp.read(request))
      const now = RequestDecoder.parseTime(url.searchParams.get("now") ?? undefined, demoDate)
      JsonHttp.send(response, 200, orders.capacity(order, now))
      return
    }
    if (method === "POST" && url.pathname === "/orders") {
      const { order, key, now } = RequestDecoder.parseCheckout(await JsonHttp.read(request), demoDate)
      JsonHttp.send(response, 200, orders.checkout(order, key, now))
      return
    }

    const match = /^\/orders\/([a-f0-9-]+)(?:\/(cancel|dispatch|deliver|returns|events))?$/.exec(url.pathname)
    if (match?.[1]) {
      await ParcelYardHttp.order(request, response, url, match[1], match[2])
      return
    }
    JsonHttp.send(response, 404, { code: "route_missing" })
  }

  /** Handle an order's lifecycle, claim, or history route. */
  private static async order(
    request: IncomingMessage,
    response: ServerResponse,
    url: URL,
    id: string,
    action: string | undefined,
  ): Promise<void> {
    const method = request.method
    if (method === "POST" && action === "returns") {
      const { claims, key, now, single } = RequestDecoder.parseReturn(await JsonHttp.read(request), demoDate)
      const receipts = orders.returnBatch(id, claims, key, now)
      const receipt = receipts[0]
      if (single && receipt) {
        JsonHttp.send(response, 201, receipt)
        return
      }
      JsonHttp.send(response, 201, { receipts, refundedCents: receipts.reduce((total, row) => total + row.refund, 0) })
      return
    }

    const now = RequestDecoder.parseTime(url.searchParams.get("now") ?? undefined, demoDate)
    if (method === "GET" && action === "events") {
      JsonHttp.send(response, 200, orders.inspect(id, now, "history"))
      return
    }
    if (method === "GET" && action === undefined) {
      JsonHttp.send(response, 200, orders.inspect(id, now, "order"))
      return
    }
    if (method === "POST" && action === "cancel") {
      JsonHttp.send(response, 200, orders.cancel(id, now))
      return
    }
    if (method === "POST" && action === "dispatch") {
      JsonHttp.send(response, 200, await orders.dispatch(id, now, RequestDecoder.parseWarehouse(url.searchParams.get("warehouse"))))
      return
    }
    if (method === "POST" && action === "deliver") {
      JsonHttp.send(response, 200, orders.deliver(id, now, RequestDecoder.parseWarehouse(url.searchParams.get("warehouse"))))
      return
    }
    JsonHttp.send(response, 404, { code: "route_missing" })
  }
}
