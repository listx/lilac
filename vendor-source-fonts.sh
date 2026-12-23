#!/usr/bin/env bash
set -euo pipefail

url_sans="https://raw.githubusercontent.com/adobe-fonts/source-sans/3.052R"
url_serif="https://raw.githubusercontent.com/adobe-fonts/source-serif/4.005R"
url_code="https://raw.githubusercontent.com/adobe-fonts/source-code-pro/2.042R-u%2F1.062R-i%2F1.026R-vf"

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

download()
{
	curl -fOL "${1}"
	check_sha256 "$(basename "${1}")" "${2}"
}

partial="${PWD}/vendor/source-fonts.partial" #
trap 'rm -rf -- "${partial}"' EXIT
rm -rf -- "${partial}"
mkdir -p "${partial}"
pushd "${partial}"

download "${url_sans}/WOFF2/VF/SourceSans3VF-Italic.otf.woff2" \
	2cac627e742dec5b6fa73a0ad243a97e189c362ea11ae85c22b2e52b214d00a3
download "${url_sans}/WOFF2/VF/SourceSans3VF-Upright.otf.woff2" \
	f9e4eac0e8f8ffdae91cf6eff3962b96e81417cba5c728bc1c89efe9510e7653

download "${url_serif}/WOFF2/VAR/SourceSerif4Variable-Italic.otf.woff2" \
	da0aa4649d3a48d10809ee4c55099abe797653abfceda94abd31b2f42a3e0f0f
download "${url_serif}/WOFF2/VAR/SourceSerif4Variable-Roman.otf.woff2" \
	f146ee102dddcc5bc7a2cf4af5bcf129832195941b92bd0a512626f390688c1e

download "${url_code}/WOFF2/VF/SourceCodeVF-Italic.otf.woff2" \
	abfb4e6c65ac8c669dbb5dbc1cf0701e1b1ea97c453c0d80f76c3544439ead2d
download "${url_code}/WOFF2/VF/SourceCodeVF-Upright.otf.woff2" \
	32a6d848b6ab7ed47ccdcfb84ab182faa333ce44afed8a470b59e1eda846895c

cat <<EOF >source-fonts.css
@font-face{
    font-family: 'Source Code Pro';
    font-weight: 200 900;
    font-style: normal;
    font-stretch: normal;
    src: url('SourceCodeVF-Upright.otf.woff2') format('woff2');
}

@font-face{
    font-family: 'Source Code Pro';
    font-weight: 200 900;
    font-style: italic;
    font-stretch: normal;
    src: url('SourceCodeVF-Italic.otf.woff2') format('woff2');
}

@font-face{
    font-family: 'Source Sans 3';
    font-weight: 200 900;
    font-style: normal;
    font-stretch: normal;
    src: url('SourceSans3VF-Upright.otf.woff2') format('woff2');
}

@font-face{
    font-family: 'Source Sans 3';
    font-weight: 200 900;
    font-style: italic;
    font-stretch: normal;
    src: url('SourceSans3VF-Italic.otf.woff2') format('woff2');
}

@font-face{
    font-family: 'Source Serif 4';
    font-weight: 200 900;
    font-style: normal;
    font-stretch: normal;
    src: url('SourceSerif4Variable-Roman.otf.woff2') format('woff2');
}

@font-face{
    font-family: 'Source Serif 4';
    font-weight: 200 900;
    font-style: italic;
    font-stretch: normal;
    src: url('SourceSerif4Variable-Italic.otf.woff2') format('woff2');
}
EOF

popd
rm -rf vendor/source-fonts
mv "${partial}" vendor/source-fonts #
