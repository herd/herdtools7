Create two inputs and give one of them an expected warning.

  $ mkdir expected
  $ printf 'output for slow\n' > expected/slow.litmus.expected
  $ printf 'output for warn\n' > expected/warn.litmus.expected
  $ printf 'warning\n' > expected/warn.litmus.expected-warn
  $ cp -R expected original

The regression runner looks for mapply in the same directory as -herd-path.
Symlink the Dune-provided mapply next to the mock herd.

  $ ln -s "$(command -v mapply7)" mapply7
  $ cat > generate <<'EOF'
  > #!/bin/sh
  > while [ "$#" -gt 1 ]; do
  >   if [ "$1" = "-o" ]; then
  >     touch "$2/slow.litmus" "$2/warn.litmus"
  >     exit
  >   fi
  >   shift
  > done
  > exit 1
  > EOF
  $ cat > herd <<'EOF'
  > #!/bin/sh
  > case "${1:-}" in
  >   *.litmus) litmus=$1 ;;
  >   *) IFS= read -r litmus || exit 2 ;;
  > esac
  > name=${litmus##*/}
  > case "$name" in
  >   slow.litmus)
  >     if [ -f force-timeout ]; then
  >       exit 154
  >     fi
  >     if [ -f force-error ]; then
  >       printf 'bad syntax\n' >&2
  >       exit 1
  >     fi
  >     printf 'output for slow\n'
  >     ;;
  >   warn.litmus)
  >     printf 'output for warn\n'
  >     printf 'warning\n' >&2
  >     ;;
  >   *) exit 2 ;;
  > esac
  > EOF
  $ chmod +x generate herd
  $ diycross_runner() {
  >   ../herd_diycross_regression_test.exe -herd-path ./herd \
  >     -diycross-path ./generate -libdir-path . -expected-dir expected "$@"
  > }
  $ diycross_runner test
  $ diycross_runner -j 2 test

Parallel promotion can regenerate both output and warning expectations.

  $ rm expected/*.expected expected/*.expected-warn
  $ diycross_runner -j 2 promote
  $ diff -r original expected

Parallel test failures identify the input and include herd's stderr.

  $ check_failure() (
  >   status=0
  >   output=$(diycross_runner "$@" 2>&1) || status=$?
  >   printf '%s\n' "$output" | sed 's#^Test not ok: .*/#Test not ok: #'
  >   exit "$status"
  > )
  $ touch force-error
  $ check_failure -j 2 test
  Test not ok: slow.litmus (Expected_failure file was missing, herd exit status 1)
  bad syntax
  Some tests had errors
  [1]
  $ rm force-error

A silent herd timeout fails the test and prevents promotion.
The expectations for both inputs are preserved.

  $ touch force-timeout
  $ check_failure test
  Test not ok: slow.litmus (Timed out, herd exit status 154)
  Some tests had errors
  [1]
  $ check_failure -j 2 test
  Test not ok: slow.litmus (Timed out, herd exit status 154)
  Some tests had errors
  [1]
  $ diycross_runner promote > promote.log 2>&1
  [1]
  $ sed 's#^Cannot promote .*/#Cannot promote #' promote.log
  Cannot promote slow.litmus (herd exit status 154)
  $ diff -r original expected
  $ diycross_runner -j 2 promote > promote.log 2>&1
  [1]
  $ sed 's#^Cannot promote .*/#Cannot promote #' promote.log
  Cannot promote slow.litmus (herd exit status 154)
  $ diff -r original expected
