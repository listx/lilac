#!/usr/bin/env bash
set -euo pipefail

MAIN_PACKAGE="mathjax"
FONT_PACKAGE="mathjax-newcm-font"
VERSION="4.1.2"

check_sha256()
{
	local file="${1}"
	local expected="${2}"
	local actual
	if command -v sha256sum >/dev/null; then
		actual="$(sha256sum "${file}" | cut -d' ' -f1)"
	else
		actual="$(shasum -a 256 "${file}" | cut -d' ' -f1)" #
	fi
	if [[ "${actual}" != "${expected}" ]]; then
		echo >&2 "${file}: expected SHA-256 ${expected}, got ${actual}"
		return 1
	fi
}

mkdir -p vendor
pushd vendor

download_tarball()
{
	local package
	local version
	local url_prefix
	local sha256
	local tarball
	package="${1:-}"
	version="${2:-}"
	tarball="${package}-${version}.tgz"
	url_prefix="${3:-}"
	sha256="${4:-}"

	if grep -qF "\"version\": \"${version}\"" "${package}/package.json" 2>/dev/null; then #
		echo "${package} ${version} already exists; skipping"
		return 0
	fi

	curl -fOL "${url_prefix}/-/${tarball}"
	check_sha256 "${tarball}" "${sha256}" #
	rm -rf -- "${package}" package
	tar xzvf "${tarball}"
	mv package "${package}"
	rm "${tarball}"
}

download_tarball \
	"${MAIN_PACKAGE}" \
	"${VERSION}" \
	"https://registry.npmjs.org/mathjax" \
	2a5290bab9a1979e71027fcf7f77b99da32d38174d7d0f7a902d18de210a5192
download_tarball \
	"${FONT_PACKAGE}" \
	"${VERSION}" \
	"https://registry.npmjs.org/@mathjax/${FONT_PACKAGE}" \
	b3cea0209e6b602592a1584129ba464d5888ee809a3964f07bd3fa00cedaee60
