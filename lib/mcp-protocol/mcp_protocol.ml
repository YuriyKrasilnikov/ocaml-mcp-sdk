(** MCP protocol implementation for OCaml.

    Provides types, codec, and error handling for the Model Context
    Protocol (MCP) specification version 2025-03-26. This library has
    zero IO dependencies. *)

module Id = Id
module Error = Error
module Annotations = Types.Annotations
module Content = Types.Content
module Tool = Types.Tool
module Tool_annotations = Types.Tool_annotations
module Call_tool_result = Types.Call_tool_result
module Resource = Types.Resource
module Resource_contents = Types.Resource_contents
module Resource_template = Types.Resource_template
module Prompt = Types.Prompt
module Prompt_argument = Types.Prompt_argument
module Prompt_message = Types.Prompt_message
module Prompt_get_result = Types.Prompt_get_result
module Progress = Types.Progress
module Logging = Types.Logging
module Logging_level = Types.Logging_level
module Completion_ref = Types.Completion_ref
module Completion_arg = Types.Completion_arg
module Completion_result = Types.Completion_result
module Sampling_params = Types.Sampling_params
module Sampling_result = Types.Sampling_result
module Model_preferences = Types.Model_preferences
module Model_hint = Types.Model_hint
module Root = Types.Root
module Server_info = Types.Server_info
module Capabilities = Types.Capabilities
module Message = Message
module Codec = Codec
