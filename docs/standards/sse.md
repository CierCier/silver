# Server-Sent Events (SSE) Standard Compliance

- **Primary Specifications**: [WHATWG HTML Living Standard §9.2 (Server-sent events)](https://html.spec.whatwg.org/multipage/server-sent-events.html), W3C Server-Sent Events Recommendation.
- **Implementation**: [`std/net/sse.ag`](../../std/net/sse.ag) (`SseStream`, `SseRecv`, `SseEvent`).
- **Test Suite**: [`tests/sse_test.ag`](../../tests/sse_test.ag).

## Compliance Table

| Feature / Capability | Specification Section | Status | API in Silver | Implementation Notes |
|:---|:---|:---:|:---|:---|
| **Event Stream MIME Negotiation** | WHATWG §9.2.4 | Not supported | `SseStream.open` | Checks for a 2xx status. It does not send `Accept: text/event-stream` or check the response's `Content-Type`. |
| **Event Name Field (`event: ...`)** | WHATWG §9.2.6 | Supported | `SseEvent.event` | Captures named event types; defaults to `"message"` if omitted. |
| **Data Field (`data: ...`)** | WHATWG §9.2.6 | Supported | `SseEvent.data` | Multi-line data buffers are joined with LF characters per specification. |
| **Event ID Tracking (`id: ...`)** | WHATWG §9.2.6 | Supported | `SseEvent.id` | Records stream event ID for client reconnection and replay tracking. |
| **Reconnection Interval (`retry: ...`)** | WHATWG §9.2.6 | Not supported | | The field is ignored; the caller decides when to reconnect. |
| **Comment Lines (`:...`)** | WHATWG §9.2.6 | Supported | `SseStream.recv()` | Heartbeat and keepalive comment lines beginning with `:` are cleanly discarded. |
| **Dispatch on Empty Line** | WHATWG §9.2.6 | Supported | `SseStream.recv()` | Dispatches accumulated event state upon reading consecutive CRLF / LF line endings. |
