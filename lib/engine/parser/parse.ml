(** Parse entry point.

    Parses JavaScript source into the internal AST via flow_parser +
    flow_bridge. *)

open Engine_ast

type parse_options = {
  module_ : bool;  (** Parse as ES module (true) or script (false) *)
}

let default_options = { module_ = false }

(** Parse a JavaScript source string into the internal AST. Returns [Ok program]
    on success, [Error errors] on parse failure. *)
let parse_string ?(options = default_options) (source : string) :
    (Js_ast.program, Flow_bridge.parse_error list) result =
  let parse_options =
    Some
      {
        Parser_env.default_parse_options with
        esproposal_decorators = true;
        types = true;
        (* Allow type annotations so we can strip them *)
      }
  in
  let ast, errors =
    if options.module_ then
      Parser_flow.program_file ~fail:false ~parse_options source None
    else Parser_flow.program_file ~fail:false ~parse_options source None
  in
  Flow_bridge.translate_with_errors ast errors

(** Parse a JavaScript source string, raising on error. *)
let parse_string_exn ?(options = default_options) (source : string) :
    Js_ast.program =
  match parse_string ~options source with
  | Ok ast -> ast
  | Error errs ->
      let msgs =
        List.map
          (fun (e : Flow_bridge.parse_error) ->
            Printf.sprintf "%d:%d: %s" e.loc.start.line e.loc.start.column
              e.message)
          errs
      in
      failwith (String.concat "\n" msgs)
