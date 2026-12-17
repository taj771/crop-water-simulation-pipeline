#!/usr/bin/env python3
r"""
Convert the manuscript body of main1.tex (article class + biblatex) into the
body of the Journal of Water Economics template.

  * \autocite{..}                  -> \citep{..}
  * \textcite{..}                  -> \citet{..}
  * \subsection*{N. Title}         -> \section{Title}        (auto-numbered)
  * \subsubsection*{N.M. Title}    -> \subsection{Title}
  * \section*{Appendix: Title}     -> \section{Title}, after \StartAppendices
  * setspace wrappers and manual \newpage removed (jwe.cls owns the layout)
  * the References block is dropped; jwe.cls + natbib rebuild it

Usage: python3 -I scripts/build_jwe_body.py <main1.tex> <out_body.tex>
"""
import re, sys, io

BODY_START, BODY_END = 53, 625        # 2. Introduction .. end of conclusion
APP_START,  APP_END  = 633, 785       # first \section*{Appendix: ..} .. last line

# Hand-written section numbers in main1.tex -> the heading they pointed at.
# main1.tex numbered: 1 Abstract, 2 Introduction, 3 Study Region,
# 4 Conceptual Framework, 5 Data and Simulation Methods, 6 Results,
# 7 Discussion and Conclusion.
OLD_SECTION_NUMBERS = {
    '2':   'Introduction',
    '3':   'Study Region',
    '3.1': 'Irrigated Agriculture in the Study Area',
    '3.2': 'Water Rights and Allocation',
    '3.3': 'Water Supply and Charges',
    '3.4': 'Drought and Supply Reliability',
    '3.5': 'Implications for the Analysis',
    '4':   'Conceptual Framework',
    '4.1': 'The Value of Irrigation Water',
    '4.2': 'Allocating Irrigation Water across Crops',
    '5':   'Data and Simulation Methods',
    '5.1': 'Data',
    '5.2': 'Simulation Methods',
    '6':   'Results',
    '6.1': 'Economic Value of Irrigation Water',
    '6.2': 'Economic Benefit Gains with Flexible Water Allocation',
    '6.3': 'Crop Rotation Heterogeneity Drives Flexible Allocation Benefits Under Climate Change',
    '7':   'Discussion and Conclusion',
}

def slug(title):
    s = re.sub(r'[^a-z0-9]+', '-', title.lower()).strip('-')
    return s[:60].rstrip('-')

def convert(text, in_appendix=False):
    stats = {}

    def count(name, n):
        stats[name] = stats.get(name, 0) + n

    n = len(re.findall(r'\\autocite\{', text)); text = text.replace(r'\autocite{', r'\citep{'); count('autocite', n)
    n = len(re.findall(r'\\textcite\{', text)); text = text.replace(r'\textcite{', r'\citet{'); count('textcite', n)

    # Headings. The manuscript numbered them by hand; jwe.cls numbers them.
    def sub_section(m):
        title = m.group(1).strip()
        count('section', 1)
        return '\\section{%s}\n\\label{sec:%s}' % (title, slug(title))

    def sub_subsection(m):
        title = m.group(1).strip()
        count('subsection', 1)
        return '\\subsection{%s}\n\\label{sec:%s}' % (title, slug(title))

    if in_appendix:
        text = re.sub(r'\\section\*\{\s*Appendix:\s*([^}]*)\}',
                      lambda m: sub_section(m), text)
    else:
        text = re.sub(r'\\subsection\*\{\s*\d+\.\s*([^}]*)\}', sub_section, text)
    text = re.sub(r'\\subsubsection\*\{\s*[\d.]+\s*([^}]*)\}', sub_subsection, text)

    # Layout overrides the class forbids.
    for env in ('singlespace', 'onehalfspace'):
        n = len(re.findall(r'\\(begin|end)\{%s\}' % env, text))
        text = re.sub(r'[ \t]*\\(begin|end)\{%s\}[ \t]*\n?' % env, '', text)
        count('spacing-env', n)
    n = len(re.findall(r'\\newpage', text))
    text = re.sub(r'[ \t]*\\newpage[ \t]*\n?', '', text)
    count('newpage', n)

    # setspace command forms (\singlespacing etc.); jwe.cls does not load setspace
    n = len(re.findall(r'\\(single|onehalf|double)spacing', text))
    text = re.sub(r'[ \t]*\\(single|onehalf|double)spacing[ \t]*\n?', '', text)
    count('spacing-cmd', n)

    # [H] comes from the float package, which jwe.cls does not load.
    n = len(re.findall(r'\\begin\{(figure|table)\}\[H\]', text))
    text = re.sub(r'\\begin\{(figure|table)\}\[H\]', r'\\begin{\1}[htbp]', text)
    count('float-H', n)

    # Hand-written "Section 6.2" references. The manuscript numbered sections by
    # hand and the abstract was section 1, so every number shifts by one once
    # jwe.cls numbers them; the template requires \ref anyway.
    def ref_for(num):
        title = OLD_SECTION_NUMBERS.get(num)
        return None if title is None else 'sec:' + slug(title)

    def sub_ref(m):
        num = m.group(2)
        lbl = ref_for(num)
        if lbl is None:
            count('section-ref-UNMAPPED', 1)
            return m.group(0)
        count('section-ref', 1)
        return '%s~\\ref{%s}' % (m.group(1), lbl)

    text = re.sub(r'(Section)(?:~|\s)(\d+(?:\.\d+)?)\b', sub_ref, text)

    # The notation table was written for the old, wider text block; as {ll} it
    # overflows jwe.cls's 426.8pt measure by 118pt. Give the definition column a
    # fixed width so it wraps. (Column widths are not a margin/spacing override.)
    n = len(re.findall(r'\\begin\{tabular\}\{ll\}', text))
    text = text.replace(
        r'\begin{tabular}{ll}',
        r'\begin{tabular}{@{}l>{\raggedright\arraybackslash}p{0.78\linewidth}@{}}')
    count('table-widened', n)

    return text, stats

def main():
    src, dst = sys.argv[1], sys.argv[2]
    lines = io.open(src, encoding='utf-8').read().split('\n')

    body = '\n'.join(lines[BODY_START - 1:BODY_END])
    apps = '\n'.join(lines[APP_START - 1:APP_END])

    for bad in (r'\printbibliography', r'\section*{References}'):
        if bad in body or bad in apps:
            print('WARNING: %s leaked into the extracted range' % bad, file=sys.stderr)

    body, s1 = convert(body, in_appendix=False)
    apps, s2 = convert(apps, in_appendix=True)

    out = (body.rstrip()
           + '\n\n\n% ===== Appendices =====\n\\StartAppendices\n\n'
           + apps.rstrip() + '\n')
    io.open(dst, 'w', encoding='utf-8').write(out)

    print('wrote', dst)
    for k in sorted(set(s1) | set(s2)):
        print('  %-14s body=%-4s appendix=%s' % (k, s1.get(k, 0), s2.get(k, 0)))

if __name__ == '__main__':
    main()
