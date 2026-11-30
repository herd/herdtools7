let ( / ) = Filename.concat

let usage =
  "validate_schema [-v|--verbose] [--schema-version N] [--herd7 EXE] [LITMUS] [--] [HERD_ARGS ...]"

let arguments () =
  let rec parse verbose version herd fixture = function
    | ("-v" | "--verbose") :: rest -> parse true version herd fixture rest
    | "--schema-version" :: n :: rest -> parse verbose (int_of_string n) herd fixture rest
    | "--herd7" :: exe :: rest -> parse verbose version (Some exe) fixture rest
    | ["--schema-version"] | ["--herd7"] -> failwith usage
    | "--help" :: _ | "-h" :: _ -> print_endline usage; exit 0
    | "--" :: rest -> verbose, version, herd, fixture, rest
    | path :: rest when fixture = None && not (String.starts_with ~prefix:"-" path) ->
        parse verbose version herd (Some path) rest
    | rest -> verbose, version, herd, fixture, rest in
  parse false 1 None None (List.tl (Array.to_list Sys.argv))

let rec fixtures path =
  if Sys.is_directory path then
    Sys.readdir path |> Array.to_list
    |> List.concat_map (fun name -> fixtures (path / name))
  else if Filename.check_suffix path ".litmus" then [path]
  else []

let variant path = match Filename.basename path with
  | "C11.litmus" -> ["-variant"; "S128"]
  | "self-modifying.litmus" -> ["-variant"; "self"]
  | "fault-handler.litmus" | "MP+tlbi-sync.ishpteoneafp+po.litmus" ->
      ["-variant"; "vmsa"]
  | _ -> []

let documents validator channel =
  let body = Buffer.create 4096 in
  let rec read current count = match input_line channel with
    | exception End_of_file ->
        if current <> None then failwith "Missing JSONEND";
        if count = 0 then failwith "No JSON output";
        count
    | line ->
        let marker = String.trim line in
        if String.starts_with ~prefix:"JSONBEGIN " marker then begin
          if current <> None then failwith "Nested JSONBEGIN";
          Buffer.clear body;
          read (Some (String.sub marker 10 (String.length marker - 10))) count
        end else if String.starts_with ~prefix:"JSONEND " marker then begin
          let name = String.sub marker 8 (String.length marker - 8) in
          if current <> Some name then failwith ("Unexpected " ^ marker);
          let json = Yojson.Basic.from_string (Buffer.contents body) in
          (match Jsonschema.validate validator json with
          | Ok () -> ()
          | Error error -> failwith (Jsonschema.Validation_error.to_string error));
          read None (count + 1)
        end else begin
          if current <> None then begin
            Buffer.add_string body line;
            Buffer.add_char body '\n'
          end;
          read current count
        end in
  read None 0

let message = function
  | Failure msg | Sys_error msg | Yojson.Json_error msg -> msg
  | e -> Printexc.to_string e


let run () =
  let verbose, version, herd, fixture, extra = arguments () in
  let dir =
    if Sys.file_exists "herd/tests/json-output/dune" then "herd/tests/json-output"
    else "." in
  let schema = Printf.sprintf "schema-v%d.json" version in
  let validator =
    let schema = Yojson.Basic.from_file (dir / schema) in
    match Jsonschema.create_validator_from_json ~schema () with
    | Ok validator -> validator
    | Error _ -> failwith "Cannot compile JSON schema" in
  let paths = match fixture with
    | Some path -> [path]
    | None -> List.sort String.compare (fixtures (dir / "fixtures")) in
  if paths = [] then failwith "No litmus fixtures found";
  let exe, prefix = match herd with
    | Some exe -> exe, []
    | None -> "dune", ["exec"; "herd/herd.exe"; "--"] in
  let check path =
    let args = [exe] @ prefix @
      ["-set-libdir"; dir / "../../libdir"; "-I"; dir / "libdir";
       "-show"; "all"; "-showevents"; "all"; "-badexecs"; "true";
       "-showinitrf"; "true"; "-showfinalrf"; "true"; "-unroll"; "3"] @
      (if fixture = None then variant path else []) @ extra @
      ["-o"; "-"; "-output-format"; "json"; path] in
    let channel = Unix.open_process_args_in exe (Array.of_list args) in
    let count = match documents validator channel with
      | count -> count
      | exception e -> ignore (Unix.close_process_in channel); raise e in
    if Unix.close_process_in channel <> Unix.WEXITED 0 then failwith "herd7 failed";
    if verbose then Printf.printf "OK: %s\n%!" (Filename.basename path);
    count in
  let count = List.fold_left (fun n path ->
    try n + check path with e -> failwith (path ^ ": " ^ message e))
    0 paths in
  Printf.printf "Validated %d documents against %s\n\n" count schema

let () =
  try run () with e -> prerr_endline (message e); exit 1
