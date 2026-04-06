# Changes

## 0.1.0 (unreleased)

- Initial release
- Full MCP 2025-03-26 specification coverage (78/79 requirements)
- Stdio transport with NDJSON framing
- Streamable HTTP transport with SSE via Expert mode and chunked encoding
- Tools, Resources, Prompts, Completion, Logging, Progress
- Session management with crypto-secure IDs
- Origin validation, authentication hook, rate limiting
- Request timeouts with progress reset
- Resumability via SSE event IDs and Last-Event-ID replay
- Server-to-client requests (sampling, roots) via Peer
- Lifecycle state machine (initialization tracking)
