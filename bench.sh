#!/usr/bin/env bash
set -euo pipefail

SCRIPT_ROOT="$(dirname "$(realpath "$0")")"
WORK="${SCRIPT_ROOT}/dist-newstyle/bench/projects"
RUNS="${BENCH_RUNS:-5}"

copy_project()
{
	mkdir -p "$1"
	git ls-files -z | xargs -0 cp -r --parents -t "$1"
}

measure()
{
	local n="$1" binary="$2"
	shift 2
	"${binary}" "$@" +RTS -trts-stats --machine-readable -RTS >/dev/null
	tr -d '[]()",' <rts-stats | awk -v name="$1" -v n="${n}" '
		$1 == "bytes" && $2 == "allocated" { mb = $3 / 1e6 }
		$1 == "total_wall_seconds" { ms = $2 * 1000 }
		END { print name, n, ms, mb }
	'
}

run_subcommands()
{
	local n="$1" binary="$2" project="$3"
	local documents
	mapfile -t documents < <(git ls-files ':(glob)*.org' 'design/*.org' 'living/*.org')

	>/dev/null pushd "${project}"
	measure "${n}" "${binary}" compile "${documents[@]}"
	measure "${n}" "${binary}" archive "${documents[@]/%.org/.lobj}" --out-file lilac.larc
	measure "${n}" "${binary}" tangle lilac.larc --out-dir .
	measure "${n}" "${binary}" weave lilac.larc --out-dir site --write-css
	>/dev/null popd
}

report()
{
	awk '
		!($1 in seen) { seen[$1]; names[++count] = $1 }
		!(($1, $2) in ms) || $3 < ms[$1, $2] { ms[$1, $2] = $3 }
		{ mb[$1, $2] = $4 }
		$2 > binaries { binaries = $2 }
		END {
			printf "%-10s", ""
			for (n = 1; n <= binaries; n++) printf "%20s", "[" n "]"
			print ""
			for (i = 1; i <= count; i++) {
				printf "%-10s", names[i]
				for (n = 1; n <= binaries; n++)
					printf "%9d ms %5d MB", ms[names[i], n], mb[names[i], n]
				print ""
			}
		}
	'
}

main()
{
	if (($# == 0)); then
		echo >&2 "usage: $0 LILAC_BINARY..."
		return 1
	fi

	local binary n run
	local binaries=()
	for binary in "$@"; do
		binaries+=("$(realpath "${binary}")")
	done

	>/dev/null pushd "${SCRIPT_ROOT}"
	for n in "${!binaries[@]}"; do
		copy_project "${WORK}/${n}"
		echo "[$((n + 1))] ${binaries[n]}"
	done
	for ((run = 0; run < RUNS; run++)); do
		for n in "${!binaries[@]}"; do #
			run_subcommands "$((n + 1))" "${binaries[n]}" "${WORK}/${n}"
		done
	done | report
}

main "$@"
