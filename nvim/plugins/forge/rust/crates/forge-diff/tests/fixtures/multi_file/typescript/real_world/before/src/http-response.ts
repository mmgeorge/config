import type { IncomingMessage, ServerResponse } from "node:http"
import { OrderError } from "./model.ts"

/** Decode HTTP request streams and publish JSON replies. */
export class JsonHttp {
  /** Assemble a request body and distinguish stream failures from invalid JSON. */
  static async read(request: IncomingMessage): Promise<unknown> {
    request.setEncoding("utf8")
    const chunks: string[] = []
    try {
      for await (const chunk of request) {
        if (typeof chunk !== "string") {
          throw new Error("Expected a UTF-8 request chunk")
        }
        chunks.push(chunk)
      }
    } catch {
      throw new OrderError("incomplete_body", 400, "The request body could not be read")
    }

    const body = chunks.join("")
    if (body.trim() === "") {
      throw new OrderError("empty_body", 400, "Send a JSON request body")
    }
    try {
      const value: unknown = JSON.parse(body)
      return value
    } catch {
      throw new OrderError("malformed_json", 400, "The body must contain valid JSON")
    }
  }

  /** Serialize the reply before sending its status and content metadata. */
  static send(response: ServerResponse, status: number, result: object): void {
    if (response.destroyed) {
      return
    }
    const body = JSON.stringify(result)
    response.writeHead(status, {
      "content-type": "application/json; charset=utf-8",
      "content-length": Buffer.byteLength(body),
    })
    response.end(body)
  }
}
