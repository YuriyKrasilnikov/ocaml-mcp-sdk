(** OCaml SDK for building MCP servers.

    Define tools with {!Tool_def.make}, create a server with {!Server.create},
    dispatch messages with {!Dispatch.handle}, and run the message loop
    with {!Run.run}. All handlers receive [notify] and optional [peer]
    for bidirectional communication. *)

module Handler = Handler
module Peer = Peer
module Tool_def = Tool_def
module Server = Server
module Dispatch = Dispatch
module Run = Run
module Log_filter = Log_filter
module Subscriptions = Subscriptions
module Notify_helpers = Notify_helpers
