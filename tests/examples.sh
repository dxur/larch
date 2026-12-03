#!/usr/bin/env sh
# Run every example at -O0 (reference interpreter), -O1, -O2 and as a native
# binary (also with LHC_CHECK_RC=1, which poisons freed memory and panics on
# any use of it); outputs must agree.
set -u
cd "$(dirname "$0")/.."
LHC=${LHC:-./target/debug/lhc}
input='Ada
hello
quit
'
fail=0
for f in examples/src/bin/*.hs; do
  ref=$(printf '%s' "$input" | "$LHC" run -O0 "$f" -- x y 2>&1; echo "exit=$?")
  for o in -O1 -O2 --native --native-checked; do
    if [ "$o" = --native-checked ]; then
      out=$(printf '%s' "$input" | LHC_CHECK_RC=1 "$LHC" run --native "$f" -- x y 2>&1; echo "exit=$?")
      out=$(printf '%s\n' "$out" | grep -v ' objects live at exit$')
    else
      out=$(printf '%s' "$input" | "$LHC" run $o "$f" -- x y 2>&1; echo "exit=$?")
    fi
    if [ "$out" = "$ref" ]; then
      echo "ok   $f $o"
    else
      echo "FAIL $f $o"; fail=1
      printf -- '--- -O0\n%s\n--- %s\n%s\n' "$ref" "$o" "$out"
    fi
  done
done
exit $fail
