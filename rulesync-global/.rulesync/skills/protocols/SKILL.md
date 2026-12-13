---
name: protocols
description: >-
  Design, implement, or review RPC clients, server dispatch, IPC, provider
  adapters, request and response types, event streams, and transport mocks.
  Use when JSON, raw method names, framing, or serialization details leak into
  feature code or tests.
---

# Protocols and transport

Keep the transport behind an application API. A caller should be able to submit a prompt, cancel an operation, or observe an event without knowing whether the peer uses JSON over stdio, a socket, or an in-process channel.

## Trace the contract before editing

Follow one existing operation from the caller through dispatch to its reply and notifications. Locate the authoritative types, generated bindings, method registry, error mapping, and recovery logic. Check how the peer distinguishes absent fields, explicit nulls, empty objects, and empty arrays. Preserve compatibility, ordering, and error behavior during an internal migration.

Use the operation's declared result type and explicit outcome. Preserve plain text verbatim, even when it looks like a number or JSON. Decode structured replies into the expected type and report malformed data. Never infer the contract by trying a parser and falling back to text. Keep transport failures separate from refusals reported by the peer.

## Audit the entire path

Review every dynamic payload, even one that only passes through a function. Trace aliases and containers as well as construction, field reads and mutations. A single consumer reading named fields often reveals the missing type. Decode a narrow projection at the first owner that knows the shape. Keep a generic envelope only until dispatch identifies the operation. Represent alternative responses with an enum. Preserve unknown data only when the contract requires it, such as opaque extension forwarding or a third-party schema loader.

Give each application method a named binding with its request, success result, failure and optional progress types. Check coverage against the authoritative registry and keep connection lifecycle operations private. In Lua, import the RPC module once per production module, then call named operations such as `rpc.active.stop(session_id, {}, callback)`. Use LuaLS annotations for callbacks and response fields. Keep JSON parsing in the transport and any required runtime checks at the decoding boundary. A forwarding helper that only returns a generic table leaves callers to reconstruct the protocol.

## Give each layer one job

| Owner | Responsibility |
| --- | --- |
| Feature | Name the operation, supply domain inputs, and act on a typed result or error. |
| Protocol | Pair each method with its request, response, and applicable errors. Describe events and closed sets of actions with discriminated types. |
| Adapter | Translate external vocabulary and version differences into application types. Validate required fields and reject invalid combinations before dispatch. |
| Transport | Encode and decode, frame messages, correlate replies, deliver events, and own connection failures, flow control, and shutdown. |

Reuse an existing SDK or schema when it describes the peer correctly. Keep shared envelope types dependency-light. Put feature-specific contracts beside their owner when moving them into a shared crate would introduce a dependency cycle.

In Rust, associate a method and response type with a serializable request. Use Serde derives and tagged enums for closed command families. A typed client can expose `client.rpc(session, request)` and provide named methods for frequent operations. Decode the envelope first when an invalid request must still receive an error addressed to its ID. Decode the payload once at the receiving boundary. Avoid building maps by hand, indexing replies by string, or serializing a value only to deserialize it into another internal type.

In Lua, centralize JSON decoding and null handling. Validate required fields before dropping object nulls and preserve array positions. Expose annotated functions for commands and typed callback results. For example, a view can call `input.apply(session, operation, callback)`. The client supplies the method name and envelope. Reuse that path in every view.

Derive the schema of a known tool from its request type. A generic tool loader can accept schemas supplied at runtime. Test its handling of an unfamiliar schema with a small dynamic example when that variability is the behavior under test.

Keep opaque extensions local to the adapter. Give known fields types even when a peer permits additional keys. Avoid a generic payload parameter that lets every caller bypass validation. Moving handwritten JSON into a macro, string, or fixture file leaves the same coupling.

## Preserve asynchronous behavior

Distinguish a transport request ID from a durable operation ID. Reuse the operation identity when retrying an uncertain outcome. Respect the existing replay policy. Keep receipt, progress, terminal completion, and cancellation distinct when the contract does. Match replies by identity and retain unrelated notifications for their consumers. Preserve the difference between a rejected operation and a disconnected peer whose outcome is unknown.

## Migrate and verify

Migrate one family end to end. Update the caller, receiving adapter, mock, and tests together. Remove the old raw entry point once callers have moved. Inspect remaining method strings and dynamic field access outside the boundary.

Use typed mock operations and observable outcomes. Exercise behavior such as rejecting a stale revision without changing a draft or delivering a handoff only once. Trust the serializer. Skip tests of derived encoding, field spelling, and round trips. Test custom logic such as routing an interleaved response, rejecting an invalid transition, or recovering from a dropped connection when a concrete failure matters. Follow the project's compatibility procedures for independently maintained peers.
