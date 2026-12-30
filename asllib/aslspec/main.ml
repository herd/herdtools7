(** A module for parsing command-line arguments and setting command-line
    options. *)
module CLI = struct
  exception CLIError of string

  let usage_msg = "aslspec [options] <spec-file1> [<spec-file2>]..."
  let arg_spec_filenames = ref []
  let arg_pp_source = ref false
  let arg_pp_final_spec = ref false
  let arg_render = ref false
  let arg_render_filename = ref "generated_macros.tex"
  let arg_debug = ref false
  let arg_render_debug = ref false
  let arg_render_debug_filename = ref "debug_generated_elements.tex"
  let set_pp_source () = arg_pp_source := true
  let set_pp_final_spec () = arg_pp_final_spec := true
  let set_render () = arg_render := true
  let set_debug () = arg_debug := true

  let set_render_out filename =
    set_render ();
    arg_render_filename := filename

  let set_render_debug filename =
    set_render ();
    arg_render_debug := true;
    arg_render_debug_filename := filename

  let speclist =
    [
      ( "--pp-source",
        Arg.Unit set_pp_source,
        "Pretty-print the source specification." );
      ( "--pp-final-spec",
        Arg.Unit set_pp_final_spec,
        "Pretty-print the finished specification, including built-ins and \
         generated definitions." );
      ( "--render",
        Arg.Unit set_render,
        "Generate files containing LaTeX macros for all elements of the \
         specification." );
      ( "--render-out",
        Arg.String set_render_out,
        "Specify a filename for the generated LaTeX macros. Implies --render."
      );
      ( "--render-debug",
        Arg.String set_render_debug,
        "Specify a filename for a stand-alone rendering of all generated LaTeX \
         macros. Implies --render." );
      ( "--debug",
        Arg.Unit set_debug,
        "Enable debug mode (more verbose error messages)." );
    ]

  type configuration = {
    spec_files : string list;
    pp_source : bool;
    pp_final_spec : bool;
    render : bool;
  }

  let anon_fun filename =
    arg_spec_filenames := !arg_spec_filenames @ [ filename ]

  let parse_args () =
    Arg.parse speclist anon_fun usage_msg;
    let () =
      if Utils.list_is_empty !arg_spec_filenames then
        raise (CLIError "No specification files given!")
    in
    {
      spec_files = !arg_spec_filenames;
      pp_source = !arg_pp_source;
      pp_final_spec = !arg_pp_final_spec;
      render = !arg_render;
    }
end

(** Pretty-print the specification to standard output. *)
let pp_std spec =
  PP.pp_spec Format.std_formatter spec;
  Format.print_newline ()

module TextColor = struct
  let red = "\027[31m"
  let green = "\027[32m"
  let reset_color = "\027[0m"
end

(** [write_to_file_with_formatter filename f] opens the file [filename] for
    writing, creates a formatter for it, and applies [f] to that formatter. The
    file is closed afterwards. *)
let write_to_file_with_formatter filename f =
  let file_channel = open_out_bin filename in
  Fun.protect
    ~finally:(fun () -> close_out_noerr file_channel)
    (fun () ->
      let file_formatter = Format.formatter_of_out_channel file_channel in
      f file_formatter)

(** Execute aslspec with the given configuration. *)
let execute config =
  let open CLI in
  let open Parsing in
  let ast =
    (* Parse the abstract syntax tree (AST) from all specification files. *)
    List.concat_map parse_spec_from_file config.spec_files
  in
  if config.pp_source then pp_std ast;
  let spec = Spec.from_ast ast in
  if config.pp_final_spec then
    pp_std (List.map (fun elem -> AST.Elem_Ordinary elem) (Spec.elements spec));
  let _render =
    if config.render then (
      let generated_macros_filename = !arg_render_filename in
      let open AST in
      write_to_file_with_formatter generated_macros_filename
        (Render.render spec);
      if !arg_debug then
        Format.fprintf Format.std_formatter
          "%sGenerated LaTeX macros into %s\n%s" TextColor.green
          generated_macros_filename TextColor.reset_color)
  in
  let _render_debug =
    if !arg_render_debug then (
      let debug_generated_elements_filename = !arg_render_debug_filename in
      write_to_file_with_formatter debug_generated_elements_filename
        (Render.render_debug spec);
      if !arg_debug then
        Format.fprintf Format.std_formatter
          "%sGenerated stand-alone LaTeX file into %s\n%s" TextColor.green
          debug_generated_elements_filename TextColor.reset_color)
  in
  ()

let loc_to_gnu_error_format loc =
  let open Lexing in
  if loc == AST.missing_location then "Unknown location"
  else
    let start_pos = loc.AST.start_pos in
    let filename = start_pos.pos_fname in
    let line = start_pos.pos_lnum in
    let column = start_pos.pos_cnum - start_pos.pos_bol + 1 in
    Format.sprintf "%s:%d:%d" filename line column

(** Main entry point. Runs aslspec for the command-line options. *)
let () =
  let config = CLI.parse_args () in
  if !CLI.arg_debug then
    (* Allow the exception stack trace to be printed for debugging. *)
    let () = execute config in
    exit 0
  else
    try
      let () = execute config in
      exit 0
    with error ->
      let error_type, msg =
        match error with
        | CLI.CLIError msg -> ("Usage Error", msg)
        | Parsing.ParseError { loc; msg } ->
            let msg =
              Format.sprintf "%s: %s" (loc_to_gnu_error_format loc) msg
            in
            ("Syntax Error", msg)
        | AST.SpecError { loc; msg } ->
            let msg =
              Format.sprintf "%s: %s" (loc_to_gnu_error_format loc) msg
            in
            ("Specification Error", msg)
        | _ -> raise error
      in
      Format.eprintf "%s%s: %s%s\n" TextColor.red error_type msg
        TextColor.reset_color;
      exit 1
