#!/usr/bin/env bash
export BENCHMARKS_RUNNER=TRUE

declare -A benchmarks=(
  [dune]="dune_bench:main"
  [action]=":action_bench"
  [memo]="memo_bench:memo_bench_main"
  [thread_pool]="thread_pool_bench:thread_pool_bench_main"
  [digest]="digest_bench:digest_bench_main"
  [path]="path_bench:path_bench_main"
)

if [[ -z "${benchmarks[$1]}" ]]; then
  echo "Unknown benchmark: $1" >&2
  echo "Available: ${!benchmarks[*]}" >&2
  exit 1
fi

IFS=: read -r test main <<< "${benchmarks[$1]}"
shift;
if [[ -n "$test" ]]; then
  export BENCH_LIB="$test"
  set -- -fork -run-without-cross-library-inlining "$@"
fi
exec ./dune.exe exec --release -- "./bench/micro/$main.exe" "$@"
