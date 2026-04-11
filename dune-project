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
 (name mcp-server-eio)
 (synopsis "OCaml MCP server SDK with eio async runtime")
 (description "High-level SDK for building MCP servers with eio. Unified dispatch pipeline, JSON Schema input validation, lifecycle management, cancellation, and progress tracking. Includes stdio transport.")
 (depends
  (ocaml (>= 5.2))
  (mcp-protocol (= :version))
  (yojson (>= 3.0))
  (jsonschema-validation (>= 0.1))
  (eio (>= 1.0))
  (eio_main (>= 1.0))
  (uri (>= 4.0))
  (alcotest :with-test)))

(package
 (name mcp-http-eio)
 (synopsis "Streamable HTTP transport for MCP servers (eio)")
 (description "Streamable HTTP transport with SSE streaming, session management, per-stream resumability, rate limiting, and origin validation for MCP servers.")
 (depends
  (ocaml (>= 5.2))
  (mcp-server-eio (= :version))
  (mcp-protocol (= :version))
  (yojson (>= 3.0))
  (eio (>= 1.0))
  (eio_main (>= 1.0))
  (cohttp-eio (>= 6.0))
  (ipaddr (>= 5.0))
  (alcotest :with-test)))
