#!/usr/bin/env python3
r"""
Migrate the biblatex bibliography (mybibfile.bib) to a BibTeX/apalike-safe
refs.bib for the Journal of Water Economics template.

apalike.bst declares no url/doi/urldate fields and sentence-cases titles, so:
  * @online/@report          -> @misc/@techreport   (not BibTeX entry types)
  * location                 -> address
  * url   = {...}            -> howpublished = {\url{...}}   (apalike prints it)
  * doi   = {...}            -> appended to note
  * titles of non-article entries are brace-protected wholesale (they are
    proper titles of statutes, guides and reports; case must survive)
  * article titles keep APA sentence case, with proper nouns brace-protected

Only entries actually cited in the manuscript are emitted.
Usage: python3 -I scripts/bib_biblatex_to_bibtex.py <in.bib> <cited_keys.txt> <out.bib>
"""
import re, sys, io

PROPER = [
    "South Saskatchewan River Irrigation District", "South Saskatchewan River Basin",
    "South Saskatchewan River", "Western US Corn Belt", "Canadian Prairie",
    "South-West Europe", "Lake Diefenbaker", "Murray--Darling", "Murray-Darling",
    "High Plains Aquifer", "High Plains", "Cadillac Desert", "New Zealand",
    "Bureau of Reclamation", "Water Security Agency", "Irrigation Act",
    "Irrigation Districts Act", "Water Act", "National Water Account",
    "Guadalquivir", "Ogallala", "Watermove", "AquaCrop-OSPy", "AquaCrop-OS",
    "AquaCrop", "CanDCS-M6", "CanDCS-U6", "ERA5-Land", "SoilGrids", "ARCWHEAT1",
    "ABARES", "SciPy", "Python", "CMIP6", "FAO", "SDG", "WSA", "RSA", "USA",
    "Saskatchewan", "Canadian", "Canada", "Australia", "Mediterranean",
    "Pakistan", "Punjab", "Wyoming", "Nebraska", "Ontario", "Chile", "Spain",
    "Italy", "Greece", "India", "Vosvozis", "Musi", "Warabandi", "Prairie",
]
# longest first so multi-word names win over their parts
PROPER.sort(key=len, reverse=True)

KEEP_CASE_TYPES = {"misc", "online", "techreport", "report", "book",
                   "manual", "phdthesis", "unpublished", "inproceedings"}

def split_entries(text):
    return [e for e in re.split(r'\n(?=@)', text) if e.strip().startswith('@')]

def key_of(e):
    m = re.match(r'@\w+\s*\{\s*([^,\s]+)', e.strip())
    return m.group(1).strip().rstrip(',') if m else None

def type_of(e):
    return re.match(r'@(\w+)', e.strip()).group(1).lower()

def find_field(e, name):
    """Return (start, end, value) spanning 'name = {value}', or None."""
    m = re.search(r'(?<![A-Za-z])' + name + r'\s*=\s*', e, re.I)
    if not m:
        return None
    i = m.end()
    if i < len(e) and e[i] == '{':
        d = 0
        for j in range(i, len(e)):
            if e[j] == '{':
                d += 1
            elif e[j] == '}':
                d -= 1
                if d == 0:
                    return (m.start(), j + 1, e[i + 1:j])
    return None

def drop_field(e, name):
    f = find_field(e, name)
    if not f:
        return e, None
    s, en, val = f
    rest = e[en:]
    # also swallow the separating comma
    m = re.match(r'\s*,', rest)
    if m:
        en += m.end()
    else:
        pre = e[:s].rstrip()
        if pre.endswith(','):
            s = len(pre) - 1
    return e[:s] + e[en:], val

def set_field(e, name, value):
    """Insert 'name = {value}' just before the entry's final closing brace."""
    j = e.rstrip().rfind('}')
    body = e[:j].rstrip()
    if not body.rstrip().endswith(','):
        body += ','
    return body + "\n  " + name + " = {" + value + "}\n" + e[j:]

def protect_title(title, etype):
    if etype in KEEP_CASE_TYPES:
        # Already wrapped as ONE balanced group? "{A} text {B}" is not.
        t = title.strip()
        if t.startswith('{') and t.endswith('}'):
            d = 0
            for i, ch in enumerate(t):
                if ch == '{':
                    d += 1
                elif ch == '}':
                    d -= 1
                    if d == 0 and i != len(t) - 1:
                        break
            else:
                return title
        return '{' + title + '}'
    # Mask spans that are already brace-protected, plus spans we protect here,
    # so a long name like "South Saskatchewan River Basin" is not re-entered by
    # a shorter one like "Saskatchewan" (which would nest the braces).
    taken = [False] * len(title)
    for m in re.finditer(r'\{[^{}]*\}', title):
        for i in range(m.start(), m.end()):
            taken[i] = True

    inserts = []  # (start, end) spans to wrap, longest names first
    for name in PROPER:
        for m in re.finditer(re.escape(name), title):
            s_, e_ = m.span()
            if any(taken[s_:e_]):
                continue
            # require a word boundary so "Canada" does not fire inside "Canadian"
            if s_ > 0 and (title[s_-1].isalnum() or title[s_-1] == '-'):
                continue
            if e_ < len(title) and (title[e_].isalnum() or title[e_] == '-'):
                continue
            for i in range(s_, e_):
                taken[i] = True
            inserts.append((s_, e_))

    for s_, e_ in sorted(inserts, reverse=True):
        title = title[:s_] + '{' + title[s_:e_] + '}' + title[e_:]
    return title

def main():
    src, keyfile, dst = sys.argv[1], sys.argv[2], sys.argv[3]
    cited = set(x.strip() for x in io.open(keyfile) if x.strip())
    entries = split_entries(io.open(src, encoding='utf-8').read())
    by_key = {key_of(e): e for e in entries}

    missing = sorted(cited - set(by_key))
    if missing:
        print("MISSING KEYS:", missing, file=sys.stderr)

    out, stats = [], {"online2misc": 0, "url": 0, "doi": 0, "location": 0, "title": 0, "date2year": 0}
    for k in sorted(cited):
        e = by_key.get(k)
        if e is None:
            continue
        e = e.strip().rstrip(',')
        etype = type_of(e)

        if etype == 'online':
            e = re.sub(r'^@online', '@misc', e, flags=re.I); stats["online2misc"] += 1
            etype = 'misc'
        elif etype == 'report':
            e = re.sub(r'^@report', '@techreport', e, flags=re.I); etype = 'techreport'

        e, loc = drop_field(e, 'location')
        if loc and not find_field(e, 'address'):
            e = set_field(e, 'address', loc); stats["location"] += 1

        e, _ = drop_field(e, 'urldate')
        e, dt = drop_field(e, 'date')
        if dt and not find_field(e, 'year'):
            ym = re.search(r'(\d{4})', dt)
            if ym:
                e = set_field(e, 'year', ym.group(1)); stats["date2year"] += 1

        # apalike prints `note` for EVERY entry type but `howpublished` only for
        # @misc, so both the URL and the DOI are appended to `note`.
        def append_note(entry, text):
            nt = find_field(entry, 'note')
            if nt:
                sep = '' if nt[2].rstrip().endswith('.') else '.'
                return entry[:nt[0]] + 'note = {' + nt[2].rstrip() + sep + ' ' + text + '}' + entry[nt[1]:]
            return set_field(entry, 'note', text)

        e, url = drop_field(e, 'url')
        if url:
            e = append_note(e, r'Available at \url{' + url.strip() + '}')
            stats["url"] += 1

        e, doi = drop_field(e, 'doi')
        if doi:
            e = append_note(e, r'doi: \url{https://doi.org/' + doi.strip() + '}')
            stats["doi"] += 1

        tf = find_field(e, 'title')
        if tf:
            s, en, val = tf
            new = protect_title(val, etype)
            if new != val:
                stats["title"] += 1
            e = e[:s] + 'title = {' + new + '}' + e[en:]

        out.append(e.rstrip().rstrip(',') + "\n")

    io.open(dst, 'w', encoding='utf-8').write(
        "% Generated by scripts/bib_biblatex_to_bibtex.py -- do not edit by hand.\n"
        "% Source: manuscript/mybibfile.bib (biblatex). Target: BibTeX + apalike (JWE).\n\n"
        + "\n".join(out))
    print(f"wrote {dst}: {len(out)} entries")
    print("  @online -> @misc :", stats["online2misc"])
    print("  url  -> howpublished:", stats["url"])
    print("  doi  -> note        :", stats["doi"])
    print("  location -> address :", stats["location"])
    print("  titles protected    :", stats["title"])
    print("  date -> year        :", stats["date2year"])

if __name__ == '__main__':
    main()
