# Examples

L2 programs in the concrete syntax of the assignment
(`let x : T = e1 in {e2}`, `while e1 do {e2}`, `if e1 then {e2} else {e3}`).
Run one with `dune exec l2 -- examples/factorial.l2`.

| Example                            | Shows                              | Result      |
| ---------------------------------- | ---------------------------------- | ----------- |
| [`max.l2`](max.l2)                 | `let`, `if` and comparison         | `7 : int`   |
| [`aliasing.l2`](aliasing.l2)       | two names for the same reference   | `42 : int`  |
| [`factorial.l2`](factorial.l2)     | `while`, assignment and sequencing | `120 : int` |
