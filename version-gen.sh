#!/bin/sh

set -eu

if [ "$#" -ne 1 ]; then
  echo "Usage: $0 <project-root>" >&2
  exit 1
fi

cd "$1"

. ./defs.sh

cat > Version.ml <<EOF
(* GENERATED, DO NOT EDIT *)
let version = "$VERSION"
let rev = "$REV"
let libdir tool =
  let ( // ) = Filename.concat in
  let source_path root = root // tool // "libdir" in
  match Herdtools_paths.(sourceroot, Sites.libdir) with
  | Some root, _ -> source_path root
  | None, dir :: _ -> (Filename.dirname dir) // tool
  | None, [] -> source_path {source_root|$(pwd -P)|source_root}
EOF
