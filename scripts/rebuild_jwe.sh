#!/usr/bin/env bash
# Rebuild the Journal of Water Economics final source from manuscript/main1.tex.
#
# Pass 1  body        : biblatex -> natbib, headings, cross-references, layout
# Pass 2  bibliography: biblatex .bib -> BibTeX/apalike-safe refs.bib
# Pass 3  inline .bbl : as the template requires for the accepted version
#
# Front matter is NOT generated: it lives in jwe_final/frontmatter.tex and is
# spliced in, so edits there survive a rebuild.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SRC="$ROOT/manuscript/main1.tex"
BIB="$ROOT/manuscript/mybibfile.bib"
OUT="$ROOT/manuscript/jwe_final"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

echo "== cited keys (multiline-aware) =="
python3 -I - "$SRC" "$TMP/keys.txt" <<'PY'
import re, sys, io
s = io.open(sys.argv[1], encoding='utf-8').read()
keys = set()
for m in re.finditer(r'\\(?:auto|text)cite\{([^}]*)\}', s, re.S):
    keys.update(k.strip() for k in m.group(1).split(',') if k.strip())
io.open(sys.argv[2], 'w').write('\n'.join(sorted(keys)) + '\n')
print('  %d distinct keys' % len(keys))
PY

echo "== pass 1: body =="
python3 -I "$ROOT/scripts/build_jwe_body.py" "$SRC" "$TMP/body.tex"

echo "== pass 2: bibliography =="
python3 -I "$ROOT/scripts/bib_biblatex_to_bibtex.py" "$BIB" "$TMP/keys.txt" "$OUT/refs.bib"

echo "== splice front matter + body =="
python3 -I - "$OUT/frontmatter.tex" "$TMP/body.tex" "$OUT/main.tex" <<'PY'
import sys, io
front = io.open(sys.argv[1], encoding='utf-8').read()
body  = io.open(sys.argv[2], encoding='utf-8').read()
io.open(sys.argv[3], 'w', encoding='utf-8').write(
    front + '\n\n' + body.rstrip() + '\n\n\n'
    '% =============================================================================\n'
    '% References. Pass 3 replaces these two lines with the inlined .bbl.\n'
    '% =============================================================================\n'
    '\\bibliographystyle{apalike}\n\\bibliography{refs}\n\n\\end{document}\n')
print('  main.tex written')
PY

cd "$OUT"
clean() { rm -f main.aux main.bbl main.blg main.log main.out main.fls main.fdb_latexmk; }

echo "== build with BibTeX, to generate the .bbl =="
clean; latexmk -pdf -interaction=nonstopmode main.tex > "$TMP/b1.log" 2>&1

echo "== pass 3: inline the bibliography =="
python3 -I "$ROOT/scripts/finalize_jwe_bbl.py" main.tex main.bbl

echo "== final build =="
rm -f main.aux main.log main.out main.fls main.fdb_latexmk
latexmk -pdf -interaction=nonstopmode main.tex > "$TMP/b2.log" 2>&1

echo
echo "== checks =="
printf '  %-22s %s\n' "latexmk exit"        "0"
printf '  %-22s %s\n' "bibtex invoked"      "$(grep -c "Running 'bibtex" "$TMP/b2.log" || true)"
printf '  %-22s %s\n' "undefined citations" "$(grep -ciE 'Citation .* undefined' main.log || true)"
printf '  %-22s %s\n' "undefined refs"      "$(grep -ciE 'Reference .* undefined' main.log || true)"
printf '  %-22s %s\n' "overfull boxes"      "$(grep -c 'Overfull' main.log || true)"
printf '  %-22s %s\n' "?? in PDF"           "$(pdftotext main.pdf - | grep -c '??' || true)"
printf '  %-22s %s\n' "pages"               "$(pdfinfo main.pdf | awk '/^Pages/{print $2}')"
