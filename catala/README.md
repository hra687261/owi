# Owi on a Catala program: `smic`

Checks with owi that the Catala program `tests/smic/Smic.catala_fr` (French hourly
minimum wage) gives exactly one value for every date from 2019 on and every
residence.

`Smic.catala_fr` and `France.catala_fr` are copied from
[catala-examples](https://github.com/CatalaLang/catala-examples)
([`smic/`](https://github.com/CatalaLang/catala-examples/tree/master/smic),
[`prologue_france/`](https://github.com/CatalaLang/catala-examples/tree/master/prologue_france)).

Tested with Catala 1.3.2 and clang 18.

```shell
# After `dune build @install` in the owi repo:
./run.sh smic -w 1 # same as ./run.sh -w 1
# Use more workers to get faster results (max = number of cpus)
```

`run.sh` compiles the Catala program to C (`clerk build -b c smic`), then
runs owi on it.

Expected: `All OK!` (about 20 s). With `year >= 2018` in
`smic_harness.c`, owi reports the scope's input check
(`date_courante >= 2019-01-01`) with `year = 2018`.

A buggy copy, `tests/smic_bug/Smic_bug.catala_fr`, has `<=` instead of `<`
in a Mayotte rule. In Mayotte the hourly wage is 8,51 € from 2023-01-01 to
2023-05-01 (excluded) and 8,70 € from 2023-05-01 on. The bug makes the first
period include 2023-05-01, so two rules give different values that day:

```shell
./run.sh smic_bug -w 1
```

Expected: `Trap: unreachable` (Catala's "Conflict between exceptions") with
`year = 2023`, `month = 5`, `day = 1`, `residence = 8` (Mayotte).

- `tests/`: the Catala programs (`smic/`, `smic_bug/`) and the module they
  use (`france/`); `clerk.toml` builds them.
- `smic_harness.c`: symbolic date and residence, runs the scope;
  `smic_bug_harness.c` reuses it on `Smic_bug`.
- `gmp.h`: replaces GMP with 64-bit integers (no Wasm GMP); paths that
  overflow them are not explored.
- `run.sh [smic|smic_bug]`: compiles the Catala program to C, then runs owi
  on it.
