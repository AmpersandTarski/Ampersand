# Experiment: ENFORCE maintained with set-based SQL (issue #1762)

This folder holds the experiment that issue #1762 asks for: the minimal script `EnforceBulk.adl`,
in which one parameter sets the number of pairs, measured once with the compiler of v6.1.1, whose
ExecEngine repairs the rules of an `ENFORCE` pair by pair, and once with the compiler of this branch,
whose rules carry the field `enforce`, so that the framework of the companion branch repairs them with
one statement per table.

## Claims, as the issue states them

1. The exported populations of `sameGroup` and `tagged` are identical for both ways after the fill
   (step 2) and after moving a tenth of the items to another group (step 3), and `evaluate/all`
   reports no violations.
2. Step 2 for 990,000 pairs stays under 60 seconds.
3. The time of steps 2 and 3 grows with the size of the violation queries, measured on their own in
   MariaDB, and stays within a small factor of that time.
4. A tag that contains `;` ends up in `tagged` without an error.

The pair-by-pair way was expected to cost about 5 ms per pair, as measured on the register of
export requirements of FC5; the measurements below try to refute the claims, and that expectation too.

## Files

- `EnforceBulk.adl` — the script of the issue, with `CONCEPT Tag` declared.
- `genpop.py N g` — the population of `inGroup` and `tag` as SQL, for N items in groups of g;
  the tag of every seventh item contains `;`, unless `SEMICOLON=0`.
- `handsql.sh N g GENERICS` — the violation queries of the compiled script on their own, and the
  set-based `INSERT … SELECT` and `DELETE … JOIN` by hand, in a MariaDB 12.3 container `enf1762-db`.
- `run.sh old|new N g OUT` — the end-to-end run on a stack of the framework branch (`enfx`, port
  9762): compile, install, load the population directly into MariaDB, time
  `GET /api/v1/admin/execengine/run`, export, move a tenth of the items, time again, export, and
  `evaluate/all`. Both ways get `memory_limit=4G` in PHP.
- `pairs.py` — the pairs of `sameGroup` and `tagged` from an export, sorted, to compare two runs.

## Results (3 December 2026, MacBook, OrbStack, MariaDB 12.3)

By hand (`handsql.sh`), on MariaDB alone:

| pairs in `sameGroup` | violation query (insert) | set-based fill | violation query (delete) after the move | set-based cleanup |
| --- | --- | --- | --- | --- |
| 9,900 | 0.14 s | 0.24 s | — | 2.3 s |
| 99,000 | 0.82 s | 1.12 s | 17.2 s | 19.9 s |

End to end (`run.sh`), `execengine/run` with the population of `inGroup` and `tag`:

| pairs (`sameGroup` + `tagged`) | old, step 2 | new, step 2 | old, step 3 | new, step 3 | exports identical | `evaluate/all` |
| --- | --- | --- | --- | --- | --- | --- |
| 20,900 | 2.1 s | 0.53 s | 1.0 s | 0.48 s | yes, both steps | no violations |
| 199,000 | 27.2 s | 14.0 s | 20.6 s | 17.8 s | yes, both steps | no violations |

With tags that contain `;`, the old way stops at the first such pair with
`InsPair() expects 5 arguments, but you have provided 6`, and the new way stores all 14,300 of them
at 99,000 items (claim 4 holds). With the default PHP limit of 128 MB, the old way ran out of memory
at 99,000 pairs before it stored one, because it holds every violation as a PHP object.

## What the results say about the claims

Claim 1 holds at both sizes. Claim 4 holds. Claim 3 holds: the set-based statements cost about the
time of their violation query (1.1 s against 0.8 s for the fill, 19.9 s against 17.2 s for the cleanup).

The expectation of 5 ms per pair is refuted for this script: the old way costs about 0.14 ms per pair
here, so the gain is a factor of 2 to 4 and not of hundreds. The 5 ms of the register of export
requirements comes from something this script does not have; the run on that register shows how
much of it the new way removes.

Claim 2 depends on the violation query of the rule that removes pairs, `sameGroup |- inGroup;inGroup~ - I[Item]`.
That query grows about quadratically (17 s at 99,000 pairs) because its translation joins
`sameGroup` with a derived table without an index; after the fill the ExecEngine evaluates it once
more, so it dominates step 2 at the large size. That is the shape of the query, which issue #1624
and #1763 concern, and not the cost per pair.
