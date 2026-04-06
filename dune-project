(lang dune 3.0)
(name ocaml-mcp-sdk)
(generate_opam_files true)

(source (github YuriyKrasilnikov/ocaml-mcp-sdk))
(documentation "https://github.com/YuriyKrasilnikov/ocaml-mcp-sdk")
(authors "Yuriy Krasilnikov")
(maintainers "Yuriy Krasilnikov")
(license Apache-2.0)

(package
 (name mcp-protocol)
 (synopsis "MCP protocol types and codec for OCaml")
 (description "Pure types and bidirectional JSON-RPC codec for the Model Context Protocol (MCP) specification 2025-03-26. Zero IO dependencies.")
 (depends
  (ocaml (>= 5.0))
  (yojson (>= 3.0))
  (ppx_yojson_conv (>= 0.17))
  (alcotest :with-test)))

(package
 (name mcp-transport)
 (synopsis "MCP transport layer with stdio and NDJSON")
 (description "Generic transport interface and stdio implementation with NDJSON framing for MCP servers.")
 (depends
  (ocaml (>= 5.0))
  (mcp-protocol (= :version))
  (yojson (>= 3.0))
  unix))

(package
 (name mcp-sdk)
 (synopsis "OCaml SDK for building MCP servers")
 (description "High-level SDK for building Model Context Protocol servers. Provides server configuration, request dispatch, lifecycle management, and handler types for tools, resources, prompts, completion, and logging.")
 (depends
  (ocaml (>= 5.0))
  (mcp-protocol (= :version))
  (mcp-transport (= :version))
  (yojson (>= 3.0))
  (alcotest :with-test)))

(package
 (name mcp-transport-http)
 (synopsis "Streamable HTTP transport for MCP servers")
 (description "Streamable HTTP transport with SSE streaming, session management, resumability, rate limiting, and authentication for MCP servers. Built on eio and cohttp-eio.")
 (depends
  (ocaml (>= 5.2))
  (mcp-protocol (= :version))
  (mcp-sdk (= :version))
  (yojson (>= 3.0))
  (eio (>= 1.0))
  (eio_main (>= 1.0))
  (cohttp-eio (>= 6.0))
  (ipaddr (>= 5.0))
  (alcotest :with-test)))
