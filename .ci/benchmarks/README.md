# Common chunk numeric comparison (#258)

The C++ routine scans one unclassed double, integer, or logical column across
all groups using the group/chunk sizes already computed in R. It does not
implement grouping, joins, reshaping, or TSV assembly. Character and classed
columns continue through the existing R comparison. This keeps the native
implementation small and avoids changing their comparison/coercion semantics.

## Reproduce

From the repository root, with package dependencies installed:

```sh
R CMD INSTALL .
Rscript .ci/benchmarks/common-chunk.R a938bfda0df4a8e8a337b1321fa294708895c47b 3
```

The baseline commit must be present in the local Git history. The script loads
and byte-compiles its original R implementation, and compares it with the
installed package. Both use the same dependency versions and copied inputs.
It checks equality of the entire common/varied result before timing. Common
cases must produce four common rows per group; the benchmark cannot silently
measure an early NULL return instead.

Reported times are medians of three repetitions with one data.table thread.
Inputs have five chunks and four vertices per group. The numeric-varied case
has no shared coordinates. The mixed-common case retains a character fill
column, exercising the unchanged R fallback. Timings include copying the
input and final output assembly, not just the C++ comparison.

The corresponding `.ci/atime/tests.R` case tracks scaling on the project CI.
Only the baseline `Slow` revision is specified: a `Fast` reference should be
added after an appropriate commit exists in upstream history.

## Local results

Intel Core i5-1240P, Ubuntu 26.04.1, R 4.6.2, data.table 1.18.6.1,
Rcpp 1.1.2, GCC 16.2 (R default C++20). Baseline: `a938bfda0df4a8e8a337b1321fa294708895c47b`.

| Scenario | Groups | Rows | R median (s) | C++ median (s) | Speedup |
|---|---:|---:|---:|---:|---:|
| numeric-common | 50 | 1000 | 0.183 | 0.018 | 10.2x |
| numeric-common | 200 | 4000 | 0.664 | 0.020 | 33.2x |
| numeric-common | 1000 | 20000 | 3.397 | 0.031 | 109.6x |
| numeric-varied | 50 | 1000 | 0.173 | 0.008 | 21.6x |
| numeric-varied | 200 | 4000 | 0.653 | 0.009 | 72.6x |
| numeric-varied | 1000 | 20000 | 3.255 | 0.016 | 203.4x |
| mixed-common | 50 | 1000 | 0.182 | 0.070 | 2.6x |
| mixed-common | 200 | 4000 | 0.657 | 0.233 | 2.8x |
| mixed-common | 1000 | 20000 | 3.251 | 1.069 | 3.0x |

These synthetic timings illustrate the scope of the optimization, not a
package-wide speed guarantee. Character-heavy data still pays for the R
comparison. The new native code also introduces an Rcpp dependency and a
C++ compiler requirement when installing from source.
