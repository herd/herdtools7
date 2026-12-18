Instruction promotion preserves the reference when herd times out, with or
without a warning.

  $ mkdir tests
  $ touch tests/slow.litmus
  $ printf 'original output\n' > original
  $ cp original tests/slow.litmus.expected
  $ ln -s "$(command -v mapply7)" mapply7
  $ cat > herd <<'EOF'
  > #!/bin/sh
  > IFS= read -r litmus || exit 2
  > if [ -f warn ]; then
  >   printf 'timed out\n' >&2
  > fi
  > exit 154
  > EOF
  $ chmod +x herd
  $ promote() {
  >   ../herd_regression_test.exe -herd-path ./herd -libdir-path . \
  >     -litmus-dir tests "$@" promote
  > }

  $ promote
  Cannot promote tests/slow.litmus (herd timed out)
  Some tests had errors
  [1]
  $ cmp original tests/slow.litmus.expected
  $ test ! -e tests/slow.litmus.expected-failure

  $ touch warn
  $ promote -j 2
  Cannot promote tests/slow.litmus (herd timed out)
  Some tests had errors
  [1]
  $ cmp original tests/slow.litmus.expected
  $ test ! -e tests/slow.litmus.expected-failure
