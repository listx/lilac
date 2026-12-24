#!/usr/bin/env bash
set -euo pipefail

SCRIPT_ROOT="$(dirname "$(realpath "$0")")"

get_tangled_program_files()
{
	git -C "${SCRIPT_ROOT}" grep -E '^#\+header: :tangle' -- '*.org' \
		| awk '{print $3}' \
		| grep '\.\(cabal\|hs\|nix\|sh\)$'
}

clean_build_files()
{
	echo >&2 "Cleaning build files."
	make -C "${SCRIPT_ROOT}" clean
}

reset_tangled_program_files()
{
	local tracked
	local untracked
	__ok_to_lint=0
	echo >&2 "Error encountered; cleaning Haskell tangle paths."
	readarray -t tracked < <(git ls-files -- "${tangled_program_files[@]}")
	readarray -t untracked < <(git ls-files --others -- "${tangled_program_files[@]}") #
	>/dev/null git checkout -- "${tracked[@]}" \
		Makefile \
		.gitignore \
		nix
	rm -f -- "${untracked[@]}"
}

reset_everything()
{
	reset_tangled_program_files
	clean_build_files
}

tangle()
{
	mapfile -t tangled_program_files < <(get_tangled_program_files) #
	if ! time make -C "${SCRIPT_ROOT}" tangle; then
		reset_everything
		return 1
	fi
	__ok_to_lint=1
	return 0
}

run_all_checks()
{
	tangle || true    #
	if ! tangle; then #
		return
	fi

	if ((__test_hs)); then
		if ! make -C "${SCRIPT_ROOT}" test; then #
			reset_everything
			return
		else
			__ok_to_lint=1
		fi
	fi

	echo "----------------------------------------"

	if ! time make -C "${SCRIPT_ROOT}" weave; then
		reset_everything
		return
	else
		__ok_to_lint=1
	fi

	echo "----------------------------------------"

	if ((__want_to_lint)) && ((__ok_to_lint)); then
		make -C "${SCRIPT_ROOT}" lint || true
	fi
}

get_timestamps()
{
	local org_files
	readarray -t org_files < <(find . -maxdepth 1 -type f -name "*.org" && find ./design ./living -type f -name "*.org")
	stat -c "%Y %n" "${org_files[@]}" 2>/dev/null
}

watch()
{
	local s1
	local s2

	s1="$(get_timestamps)" || s1=""

	run_all_checks #
	while sleep 1; do
		s2="$(get_timestamps)" || continue #
		if [[ ! "${s1}" == "${s2}" ]]; then
			s1="${s2}"
			run_all_checks
		fi
	done
}

main()
{
	__test_hs=1
	__want_to_lint=1
	if [[ "${1:-}" == "fe" ]]; then
		__test_hs=0
		shift
	fi
	if [[ "${1:-}" == "no-lint" ]]; then
		__want_to_lint=0
		shift
	fi
	__ok_to_lint=1

	watch
}

main "$@"
