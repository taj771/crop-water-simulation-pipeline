#!/usr/bin/env python3
r"""
Pass 3: inline the bibliography, as the JWE template requires for the final
accepted version ("copy the contents of the .bbl file here and comment out the
lines below").

Idempotent. The inlined block is delimited, so re-running after refs.bib or the
citations change simply replaces it -- the inline copy can never go stale as
long as this script is re-run (it is also what the build script calls).

Usage: python3 -I scripts/finalize_jwe_bbl.py <main.tex> <main.bbl>
"""
import io, re, sys, hashlib

BEGIN = '% >>> BEGIN INLINED BIBLIOGRAPHY (scripts/finalize_jwe_bbl.py) >>>'
END   = '% <<< END INLINED BIBLIOGRAPHY <<<'

LIVE = """\\bibliographystyle{apalike}
\\bibliography{refs}"""


def main():
    texp, bblp = sys.argv[1], sys.argv[2]
    tex = io.open(texp, encoding='utf-8').read()
    bbl = io.open(bblp, encoding='utf-8').read().strip()

    n_items = len(re.findall(r'\\bibitem', bbl))
    if n_items == 0:
        sys.exit('refusing to inline: %s contains no \\bibitem' % bblp)

    digest = hashlib.sha256(bbl.encode()).hexdigest()[:12]
    block = (BEGIN + '\n'
             + '%% %d entries, bbl sha256:%s\n' % (n_items, digest)
             + '%% Regenerate: latexmk -pdf with the two lines below uncommented,\n'
             + '%% then re-run scripts/finalize_jwe_bbl.py.\n'
             + '%' + LIVE.replace('\n', '\n%') + '\n\n'
             + bbl + '\n'
             + END)

    if BEGIN in tex:                      # already inlined -> replace in place
        tex = re.sub(re.escape(BEGIN) + r'.*?' + re.escape(END), lambda m: block,
                     tex, flags=re.S)
        action = 'replaced'
    elif LIVE in tex:                     # first run -> swap the live lines out
        tex = tex.replace(LIVE, block)
        action = 'inlined'
    else:
        sys.exit('refusing: found neither the inlined block nor the '
                 '\\bibliographystyle/\\bibliography lines in %s' % texp)

    io.open(texp, 'w', encoding='utf-8').write(tex)
    print('%s %d bibliography entries into %s (sha256:%s)'
          % (action, n_items, texp, digest))


if __name__ == '__main__':
    main()
