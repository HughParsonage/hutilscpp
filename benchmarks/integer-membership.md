# Integer membership benchmarks

The baseline is the unmodified PR #66 head at `d3e42887f955ed271371ef9cfc0cc7673d1c1aa5`. The revision is the integer membership implementation in this branch. The main runs used R 4.6.1, Ubuntu GCC 13.3.0, the package's ordinary `-O2` build and OpenMP on an Intel Core i7-6800K (6 cores, 12 hardware threads). Expressions requested one or four threads. The direct and base R functions used one. The serial cross-check used Clang 18.1.3 at `-O2` on the same machine.

The benchmark checks each result against a base R reference before timing. It reports the median of 21 calls and records total and largest R allocations in one separate `Rprofmem()` call. Zero bytes means the profiler recorded no allocation. The three-key workloads use the same row indices with only the key values remapped. The equality cases time both orders of two short-circuiting `alls()` calls. The diagnostics reference reuses its membership vector for the outside count and first outside position. The fresh sequence is constructed inside each measured call.

## Reproduce

From the repository root, with `bench` and the package dependencies installed:

```sh
membership_bench=$(mktemp -d /tmp/hutilscpp-membership-bench.XXXXXX)
mkdir -p "$membership_bench"/{pr66-source,pr66-lib,revised-lib}
git archive d3e42887f955ed271371ef9cfc0cc7673d1c1aa5 |
  tar -x -C "$membership_bench/pr66-source"
R CMD INSTALL --preclean -l "$membership_bench/pr66-lib" "$membership_bench/pr66-source"
R CMD INSTALL --preclean -l "$membership_bench/revised-lib" .
R_LIBS="$membership_bench/pr66-lib" MEMBERSHIP_ITERATIONS=21 \
  Rscript --vanilla benchmarks/integer-membership.R pr66 "$membership_bench/pr66.csv"
R_LIBS="$membership_bench/revised-lib" MEMBERSHIP_ITERATIONS=21 \
  Rscript --vanilla benchmarks/integer-membership.R revised "$membership_bench/revised.csv"
```

Set `MEMBERSHIP_THREADS=1` for a serial build. The script defaults to 4,194,304 rows and has a separate fresh and warm 4,194,304-element sequence test. `MEMBERSHIP_ROWS` changes the main workload size. An R build with memory profiling supports the allocation measurements.

## Results

The [combined measurements](integer-membership-results.csv) contain both row sizes, the layout trials and the paired runs. Filter `suite` for `comparison`, `layout` or `scale`. Timings are in seconds and allocation sizes are in bytes. `timed_calls` gives the number of calls in each median. The `paired_range` rows keep individual calls.

The table shows full scans at one thread. Each cell gives the median and total bytes recorded. The base R column is from the revised run.

| Subset or coverage workload | PR #66 expression | Revised expression | Direct | Base R |
| --- | ---: | ---: | ---: | ---: |
| Three sparse keys, all rows inside | 10.31 ms / 568 B | 1.76 ms / 0 B | 1.93 ms / 0 B | 54.96 ms / 50.33 MB |
| Three sparse keys, final key missing | 7.26 ms / 568 B | 1.28 ms / 0 B | 1.53 ms / 0 B | 48.89 ms / 50.33 MB |
| 26 consecutive keys, all rows inside | 1.56 ms / 0 B | 1.87 ms / 0 B | 1.73 ms / 0 B | 31.09 ms / 50.33 MB |
| 4,096 consecutive keys, all rows inside | 1.70 ms / 4,152 B | 1.53 ms / 0 B | 1.49 ms / 0 B | 52.99 ms / 50.38 MB |
| 26 keys with holes, all rows inside | 5.42 ms / 0 B | 3.53 ms / 0 B | 3.53 ms / 0 B | 28.94 ms / 50.33 MB |

To check range throughput separately, three one-thread trials alternated the two installed builds on the same logical CPU. Each trial used 31 calls per case. The median of the trial medians was 1.67 ms on PR #66 and 1.54 ms on the revision for 26 keys. For 4,096 keys it was 1.53 ms and 1.57 ms. Use `MEMBERSHIP_CASES=ranges MEMBERSHIP_THREADS=1 MEMBERSHIP_ITERATIONS=31` to run these cases.

The four-thread expressions took 0.45 ms for the sparse subset and 0.58 ms for the 4,096-key subset, down from 3.50 ms and 0.61 ms on the baseline.

Both equality orders are shown at one thread. The direct equality tracks required keys until coverage, then checks the suffix for an outsider. All three revised equality cases below used 4,152 B for the direct call, including when coverage failed. Coverage-first short-circuits sooner when the final key is missing.

| Equality with 4,096 keys | PR #66 subset first | PR #66 coverage first | Revised subset first | Revised coverage first | Direct | Base R |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Complete | 1.81 ms | 1.97 ms | 1.55 ms | 1.40 ms | 1.68 ms | 137.28 ms |
| All rows valid, final key missing | 5.32 ms | 3.76 ms | 5.15 ms | 3.89 ms | 4.45 ms | 147.62 ms |
| Outsider in final row | 1.62 ms | 1.69 ms | 1.79 ms | 1.80 ms | 1.60 ms | 42.15 ms |
| Outsider in first row | 16.3 µs | 85.9 µs | 5.7 µs | 17.0 µs | 3.5 µs | 40.60 ms |

| Other workload | Revised direct | Base R |
| --- | ---: | ---: |
| `setcheck()`, 4,096 required keys, late outsider | 1.82 ms / 4,152 B | 152.93 ms / 117.61 MB |
| `setcounts()`, 4,096 required keys, late outsider | 6.27 ms / 16,432 B | 66.17 ms / 50.43 MB |
| `setequal_by()`, 1,024 interleaved groups, 130 required keys | 2.37 ms / 1.10 MB | 42.14 ms / 15.81 MB |
| `first_in()`, fresh compact sequence | 3.3 µs / 0 B | 43.95 ms / 67.11 MB |
| `first_in()`, warm sequence | 1.7 µs / 0 B | 44.80 ms / 67.11 MB |

The fresh expression first-hit query took 5.4 µs with zero recorded allocations. On the PR build it took 1.98 ms and allocated a 16,777,264-byte block. Both builds recorded zero bytes for the warm expression call.

## One billion rows

The scale runs use the same GCC and R build on six physical cores. Each resident integer input occupies 4.00 GB. Input construction is outside the recorded time and allocations, except for the fresh `seq_len()` case. The native runs report five-call medians at one and six requested threads. The base R runs report three-call medians with a collection before each timed call. The grouped case has 1,024 interleaved groups and two resident inputs.

| Workload | PR #66, 1 / 6 threads | Revised, 1 / 6 threads | Direct, 1 thread | Base R |
| --- | ---: | ---: | ---: | ---: |
| Subset, three adjacent keys | 0.461 s / 0.106 s | 0.364 s / 0.095 s | 0.370 s | — |
| Subset, three keys with holes | 1.486 s / 0.261 s | 0.427 s / 0.096 s | 0.434 s | — |
| Subset, three sparse keys | 2.741 s / 0.511 s | 0.458 s / 0.131 s | 0.453 s | 14.553 s |
| Subset, 26 consecutive keys | 0.462 s / 0.104 s | 0.409 s / 0.155 s | 0.395 s | 12.260 s |
| Subset, 4,096 consecutive keys | 0.462 s / 0.101 s | 0.395 s / 0.110 s | 0.398 s | — |
| Coverage, sparse key missing | 1.948 s / 0.352 s | 0.337 s / 0.106 s | 0.343 s | — |
| Coverage, all 26 keys found early | 5.2 µs / 10.3 µs | 6.6 µs / 9.9 µs | 2.8 µs | — |

The six-thread 26-key timing varied across separate runs, so the paired range trial alternated native calls over the same resident vector. Each cell gives the median of seven calls per build.

| Required keys | PR #66, 1 / 6 threads | Revised, 1 / 6 threads |
| --- | ---: | ---: |
| 26 | 0.470 s / 0.100 s | 0.432 s / 0.103 s |
| 4,096 | 0.462 s / 0.101 s | 0.433 s / 0.101 s |

| 4,096-key equality | PR #66 subset first, 1 / 6 | PR #66 coverage first, 1 / 6 | Revised subset first, 1 / 6 | Revised coverage first, 1 / 6 | Fused direct |
| --- | ---: | ---: | ---: | ---: | ---: |
| Complete | 0.428 s / 0.104 s | 0.460 s / 0.114 s | 0.424 s / 0.107 s | 0.433 s / 0.108 s | 0.398 s |
| Last key missing | 1.390 s / 0.276 s | 0.973 s / 0.178 s | 1.439 s / 0.299 s | 1.037 s / 0.199 s | 1.185 s |
| Outsider in final row | 0.465 s / 0.102 s | 0.460 s / 0.106 s | 0.431 s / 0.105 s | 0.429 s / 0.108 s | 0.429 s |

| Other workload | Direct median and total R allocations | Base R median and total R allocations |
| --- | ---: | ---: |
| `setcheck()`, outsider in final row | 0.378 s / 4,152 B | 57.737 s / 28.59 GB |
| `setcounts()`, outsider in final row | 1.402 s / 16,432 B | — |
| `setequal_by()`, 1,024 interleaved groups | 5.415 s / 28,424 B | — |
| `first_in()`, fresh compact sequence | 3.2 µs / 7,056 B | — |

The first-hit expression on the fresh sequence went from 2.253 s and a 4.00 GB allocation to 5.8 µs and 8,912 B recorded. The one-thread sparse subset recorded 568 B on PR #66 and 0 B on the revision. Base R recorded 12.00 GB.

Use the libraries from the reproduction commands above. Run one build at a time. The measurements used `taskset -c 0-5` on this machine.

```sh
for build in pr66 revised; do
  R_LIBS="$membership_bench/$build-lib" MEMBERSHIP_CASES=scale \
    MEMBERSHIP_METHODS=native MEMBERSHIP_ROWS=1000000000 \
    MEMBERSHIP_THREADS=1,6 MEMBERSHIP_ITERATIONS=5 \
    Rscript --vanilla benchmarks/integer-membership.R "$build" "$membership_bench/$build-billion.csv"
done
R_LIBS="$membership_bench/revised-lib" MEMBERSHIP_CASES=scale \
  MEMBERSHIP_METHODS=base MEMBERSHIP_ROWS=1000000000 \
  MEMBERSHIP_THREADS=1 MEMBERSHIP_ITERATIONS=3 \
  MEMBERSHIP_SELECT=sparse_all/subset,26_complete/subset,4096_late_outside/diagnose \
  Rscript --vanilla benchmarks/integer-membership.R revised "$membership_bench/base-billion.csv"
R_LIBS="$membership_bench/revised-lib" MEMBERSHIP_CASES=paired_ranges \
  MEMBERSHIP_PR66_DLL="$membership_bench/pr66-lib/hutilscpp/libs/hutilscpp.so" \
  MEMBERSHIP_ROWS=1000000000 MEMBERSHIP_THREADS=1,6 MEMBERSHIP_ITERATIONS=7 \
  Rscript --vanilla benchmarks/integer-membership.R revised "$membership_bench/paired-billion.csv"
```

## Representation choices

For a 26-key domain with holes across 51 positions, the exploratory bounded byte table took 3.64 ms for full membership at one thread. The bit-mask lookup took 5.21 ms. The revised lookup uses the table and retains masks for seen keys in small coverage and grouped scans.

The shuffled missing-key cases below compare a byte per slot with one bit per slot. These are one-thread equality medians, with total bytes recorded per call.

| Required keys | Byte marks | Packed marks |
| --- | ---: | ---: |
| 4,096 | 4.58 ms / 4,152 B | 6.58 ms / 568 B |
| 65,536 | 5.40 ms / 65,592 B | 7.09 ms / 8,248 B |
| 262,144 | 9.88 ms / 262,200 B | 6.63 ms / 32,824 B |
| 1,048,576 | 13.86 ms / 1,048,632 B | 8.47 ms / 131,128 B |

The revision uses byte marks through 65,536 slots and packed marks above that. Four-thread coverage helped through 65,536 required keys. At a quarter million to a million required keys, shared claims slowed the exploratory four-thread scan. The revision uses one thread for coverage above 65,536 required keys. Membership-only scans still accept the requested thread count.

To benchmark the mark layouts, set `MEMBERSHIP_LAYOUT=adaptive` for the layout cases. In temporary source copies set `IM_BYTE_MARKS_MAX` in `src/Cinteger_membership.c` to `0` for packed marks or `UINT64_MAX` for byte marks, compile each into its own library, and run the same script with `MEMBERSHIP_LAYOUT=packed` or `MEMBERSHIP_LAYOUT=byte`. The exploratory CSV preserves the bit-mask and byte-table trial and the measurements taken before the large-coverage thread cutoff.
