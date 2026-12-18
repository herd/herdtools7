Program order and rf-reg both connect events 2 and 5. DOT layout and
thread labels do not affect the relations emitted in JSON.

  $ edges () { herd7 -set-libdir ../../libdir -show all -showevents all -output-format json -o - "$@" fixtures/L003.litmus | grep '"relation":' | sed 's/,$//'; }
  $ edges -graph cluster > cluster
  $ grep '"source": 2, "target": 5' cluster
          { "relation": "rf-reg", "source": 2, "target": 5 }
          { "relation": "po", "source": 2, "target": 5 }
  $ edges -graph columns | diff -u cluster -
  $ edges -graph free -showthread true | diff -u cluster -
  $ edges -graph free -showthread false | diff -u cluster -

Explicitly hiding program order leaves the other relations intact.

  $ grep -v '"relation": "po"' cluster > hidden
  $ edges -showpo false | diff -u hidden -
  $ edges -unshow po | diff -u hidden -
