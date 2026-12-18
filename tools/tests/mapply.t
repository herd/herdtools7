When no command is given, mapply applies echo to command-line tokens.

  $ mapply7 one two
  one
  two

When no tokens are given, mapply reads them from standard input.

  $ printf 'one\ntwo\n' | mapply7
  one
  two

An explicit command and its arguments can still be given after "--".

  $ mapply7 three -- echo one two
  one two three

Token arguments come last by default. However,
with  option `-token-position first` it comes first.

  $ mapply7 -token-position first one -- echo two three
  one two three

The separator must be followed by a command.

  $ mapply7 one -- 2>&1 | sed -n '1p'
  mapply7: -- must be followed by a command.

  $ mapply7 one -- > /dev/null 2>&1
  [2]

Tokens and command arguments containing spaces remain individual arguments.
Use test to verify mapply is not using more than one argument

  $ mapply7 'argument with spaces.litmus' -- test 'argument with spaces.litmus' =

  $ mapply7 -j 2 'argument with spaces.litmus' -- test 'argument with spaces.litmus' =

Mapply propagates the first non-zero status when requested.

  $ mapply7 -exit true one.litmus -- false
  [1]

  $ mapply7 -j 2 -exit true one.litmus -- false
  [1]

Otherwise it doesn't propagate the status code

  $ mapply7 one.l§itmus -- false

  $ mapply7 -j 2 one.litmus -- false

Result records contain each task's ID, exit status and output line
counts, followed by stdout and stderr.

  $ mapply7 -result -exit true -j 2 token -- sh -c 'echo out; echo err >&2; exit 7'
  0 7 1 1
  out
  err
  [7]

Result records preserve blank lines and a final line without a newline.

  $ mapply7 -result -j 1 token -- sh -c 'printf "first\n\nlast\n\n"; printf "\nwarning" >&2' | awk '{ print "[" $0 "]" }'
  [0 0 4 2]
  [first]
  []
  [last]
  []
  []
  [warning]

Result mode also works with one worker. Commands that read stdin see EOF.

  $ mapply7 -result -j 1 token -- sh -c 'cat'
  0 0 0 0

With one worker, result mode propagates the first failure in argument order.

  $ mapply7 -result -j 1 -exit true 7 9 -- sh -c 'exit "$0"'
  0 7 0 0
  1 9 0 0
  [7]

Task IDs start at zero and follow the expanded list, even when the records
are emitted in a different order.

  $ mapply7 -result -j 2 one two three | awk '{ header = $0; getline; print header, $0 }' | sort
  0 0 1 0 one
  1 0 1 0 two
  2 0 1 0 three

  $ printf 'one\ntwo\nthree\n' | mapply7 -result -j 2 | awk '{ header = $0; getline; print header, $0 }' | sort
  0 0 1 0 one
  1 0 1 0 two
  2 0 1 0 three

Blank lines and comments in an index file do not get task IDs.

  $ printf '# Test inputs\none\n\ntwo\nthree\n' > @inputs
  $ mapply7 -result -j 2 @inputs | awk '{ header = $0; getline; print header, $0 }' | sort
  0 0 1 0 one
  1 0 1 0 two
  2 0 1 0 three

A missing index fails the invocation.

  $ mapply7 -result -j 1 -exit true @missing-index
  Fatal error: exception Base.Misc.Fatal("open_in failed: @missing-index: No such file or directory")
  [2]
