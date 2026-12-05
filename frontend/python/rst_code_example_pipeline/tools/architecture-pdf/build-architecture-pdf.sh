#!/usr/bin/env bash
set -euo pipefail

if [[ ${1:-} == --help || ${1:-} == -h ]]; then
    cat <<'EOF'
Usage: build-architecture-pdf.sh [output.pdf]

Build ARCHITECTURE.md with a table of contents and vector flowcharts.
The output defaults to ARCHITECTURE.pdf in the current directory.
Put Mermaid CLI 12.2+, Pandoc, and pdfLaTeX with fvextra and adjustbox on PATH.
Set MERMAID_PUPPETEER_CONFIG to use a custom Puppeteer JSON configuration.
EOF
    exit 0
fi
if (( $# > 1 )); then
    printf 'Usage: %s [output.pdf]\n' "${0##*/}" >&2
    exit 2
fi

for tool in mmdc pandoc pdflatex; do
    if ! command -v "$tool" >/dev/null; then
        printf 'Required tool is missing from PATH: %s\n' "$tool" >&2
        exit 1
    fi
done

tool_dir=$(cd -- "$(dirname -- "$0")" && pwd)
output=${1:-ARCHITECTURE.pdf}
if [[ $output != /* ]]; then
    output=$PWD/$output
fi
if [[ $output != *.pdf || -d $output ]]; then
    printf 'Expected a PDF filename: %s\n' "$output" >&2
    exit 2
fi

puppeteer_args=()
if [[ -n ${MERMAID_PUPPETEER_CONFIG:-} ]]; then
    puppeteer_config=$(realpath -- "$MERMAID_PUPPETEER_CONFIG")
    puppeteer_args=(--puppeteerConfigFile "$puppeteer_config")
fi

build_dir=$(mktemp -d)
pending_pdf=
cleanup() {
    rm -rf -- "$build_dir"
    if [[ -n $pending_pdf ]]; then
        rm -f -- "$pending_pdf"
    fi
}
trap cleanup EXIT

mmdc --input "$tool_dir/../../ARCHITECTURE.md" \
    --output "$build_dir/architecture-rendered.md" --outputFormat pdf \
    --jobs 2 --configFile "$tool_dir/architecture-mermaid.json" \
    "${puppeteer_args[@]}"

(
    cd -- "$build_dir"
    pandoc architecture-rendered.md \
        --from=gfm-implicit_figures --pdf-engine=pdflatex \
        --shift-heading-level-by=-1 --toc --toc-depth=4 \
        -V block-headings -V geometry:margin=1in --no-highlight \
        --include-in-header="$tool_dir/architecture-pdf.tex" \
        --lua-filter="$tool_dir/architecture-pdf.lua" \
        --output=ARCHITECTURE.pdf
)

pending_pdf=$(mktemp -- "$(dirname -- "$output")/.architecture-pdf.XXXXXX")
if [[ -f $output ]]; then
    chmod --reference="$output" -- "$pending_pdf"
else
    chmod 0644 -- "$pending_pdf"
fi
cat -- "$build_dir/ARCHITECTURE.pdf" > "$pending_pdf"
mv -fT -- "$pending_pdf" "$output"
pending_pdf=
printf 'Wrote %s\n' "$output"
