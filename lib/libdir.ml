let ( // ) = Filename.concat

let path tool =
  let source_path root = root // tool // "libdir" in
  match Herdtools_paths.sourceroot, Herdtools_paths.Sites.libdir with
  | Some root, _ -> source_path root
  | None, dir :: _ -> (Filename.dirname dir) // tool
  | None, [] -> source_path Root_path.v
