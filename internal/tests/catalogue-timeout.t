Both catalogue inputs pass until the fake herd times out on one of them.
Mock herd to force a timeout.

  $ mkdir catalogue
  $ touch catalogue/control.litmus catalogue/slow.litmus catalogue/model.cat
  $ cat > catalogue/shelf.py <<'EOF'
  > record = "AArch64"
  > cats = ["model.cat"]
  > cfgs = []
  > tests = ["control.litmus", "slow.litmus"]
  > EOF
  $ printf 'control Allowed\nslow Allowed\n' > catalogue/kinds.txt
  $ cp catalogue/kinds.txt original-kinds.txt

The runner looks for mapply7 next to the executable passed to -herd-path.
With the mock at ./herd, symlink the Dune-provided mapply7 to ./mapply7.

  $ ln -s "$(command -v mapply7)" mapply7
  $ cat > herd <<'EOF'
  > #!/bin/sh
  > run_test() {
  >   name=${1##*/}
  >   name=${name%.litmus}
  >   if [ "$name" = slow ] && [ -f force-timeout ]; then
  >     printf 'Warning: File "%s": timed out\n' "$1" >&2
  >     exit 154
  >   fi
  >   printf 'Test %s Allowed\nObservation %s Always 1 0\n' "$name" "$name"
  > }
  > case "${1:-}" in
  >   *.litmus) run_test "$1" ;;
  >   *) while IFS= read -r litmus; do run_test "$litmus"; done ;;
  > esac
  > EOF
  $ chmod +x herd
  $ catalogue() {
  >   ../herd_catalogue_regression_test.exe -herd-path ./herd \
  >     -libdir-path . -shelf-path catalogue/shelf.py \
  >     -kinds-path catalogue/kinds.txt "$@"
  > }
  $ catalogue test
  $ catalogue -j 2 test

Only the timed-out input is listed. A failed promotion preserves kinds.txt.

  $ touch force-timeout
  $ catalogue test
  Warning: a test timed out in catalogue catalogue: slow
  [1]
  $ catalogue promote
  Fatal error: Timeout for tests in catalogue catalogue: slow
  [1]
  $ cmp original-kinds.txt catalogue/kinds.txt
  $ catalogue -j 2 test
  Warning: a test timed out in catalogue catalogue: slow
  [1]
  $ catalogue -j 2 promote
  Fatal error: Timeout for tests in catalogue catalogue: slow
  [1]
  $ cmp original-kinds.txt catalogue/kinds.txt
