#!/usr/bin/env python3
"""Build a Word copy of the manuscript from manuscript/main1.tex.

main1.tex is the single source: the PDF is produced by pdflatex, and this script produces the
Word copy that Dr. Pat reads. Pandoc alone is not enough, because LaTeX does the numbering that
Word users expect to see, so four things are fixed first, on a temporary copy (main1.tex itself
is never modified):

  1. every \\ref is replaced with the number LaTeX printed, read from build2/main1.aux
  2. numbered display equations get a visible "(N)" -- pandoc does not number equations in docx
  3. captions become "Figure N: ..." / "Table N: ..." -- pandoc writes the caption text only
  4. .pdf figures are swapped for their .png twins -- Word often cannot render embedded PDFs

Usage:  python3 scripts/make_manuscript_docx.py [--out manuscript/main1_YYYY-MM-DD.docx]

Compiles main1.tex internally to get the numbering, so no prior build is needed.
"""
import argparse, datetime, os, re, shutil, subprocess, sys, tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TEX = os.path.join(ROOT, "manuscript", "main1.tex")
BIB = os.path.join(ROOT, "manuscript", "mybibfile.bib")
REF = os.path.join(ROOT, "manuscript", "reference_academic.docx")
FIGDIR = os.path.join(ROOT, "manuscript", "Figures2")
def load_numbers():
    """Compile main1.tex in a scratch directory and read the numbers LaTeX assigned.

    Compiling here rather than reusing whatever .aux is lying around: a stale .aux silently
    gives wrong numbers, which is worse than a slow build.
    """
    work = tempfile.mkdtemp(prefix="main1_aux_")
    try:
        shutil.copy(TEX, work)
        shutil.copy(BIB, work)
        figs = os.path.join(work, "Figures2")
        os.makedirs(figs, exist_ok=True)
        shutil.copytree(FIGDIR, figs, dirs_exist_ok=True)
        quiet = dict(stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, cwd=work)
        for _ in range(2):
            subprocess.run(["pdflatex", "-interaction=nonstopmode", "main1.tex"], **quiet)
            subprocess.run(["biber", "main1"], **quiet)
        aux = os.path.join(work, "main1.aux")
        if not os.path.exists(aux):
            sys.exit("pdflatex produced no .aux - cannot number the Word copy.")
        txt = open(aux, encoding="utf8", errors="replace").read()
        num = {m.group(1): m.group(2)
               for m in re.finditer(r"\\newlabel\{([^}]+)\}\{\{([^}]*)\}", txt)}
        if not num:
            sys.exit("No labels in the generated .aux.")
        return num, "freshly compiled"
    finally:
        shutil.rmtree(work, ignore_errors=True)


def resolve_refs(s, num):
    return re.subn(r"\\ref\{([^}]+)\}", lambda m: num.get(m.group(1), m.group(0)), s)


def number_equations(s, num):
    """Append (N) inside each labelled equation. Matched one environment at a time so an
    unlabelled equation cannot swallow the next equation's label."""
    tagged = []

    def one(m):
        body = m.group(1)
        lbls = re.findall(r"\\label\{([^}]+)\}", body)
        if not lbls or lbls[0] not in num:
            return m.group(0)
        n = num[lbls[0]]
        tagged.append(n)
        clean = re.sub(r"\\label\{[^}]+\}", "", body).rstrip()
        return "\\begin{equation}" + clean + r"\qquad\text{(" + n + ")}" + "\n\\end{equation}"

    s = re.sub(r"\\begin\{equation\}(.*?)\\end\{equation\}", one, s, flags=re.S)
    return s, tagged


def number_captions(s, num):
    """\\caption{X}\\label{fig:y}  ->  \\caption{Figure N: X}"""
    done = []

    def one(m):
        text, lbl = m.group(1), m.group(2)
        if lbl not in num:
            return m.group(0)
        kind = "Table" if lbl.lower().startswith("tab") else "Figure"
        done.append(f"{kind} {num[lbl]}")
        return "\\caption{" + kind + " " + num[lbl] + ": " + text + "}\\label{" + lbl + "}"

    # caption and label may sit on the same line or be separated by whitespace
    s = re.sub(r"\\caption\{((?:[^{}]|\{[^{}]*\})*)\}\s*\\label\{([^}]+)\}", one, s, flags=re.S)
    return s, done


def flatten_description_lists(s):
    """Turn a description list into plain paragraphs, keeping the symbol.

        \\item[$Y=$] crop yield   ->   $Y=$ crop yield

    Pandoc drops the bracketed label of a description item when it is math, so the variable
    definitions arrive in Word as bare text with no symbols. Plain paragraphs rather than a
    bulleted list, to match how the PDF sets them.
    """
    n = [0]

    def one(m):
        out = []
        for raw in re.split(r"\\item", m.group(1)):
            raw = raw.strip()
            if not raw:
                continue
            lab = re.match(r"\[([^\]]*)\]\s*(.*)", raw, flags=re.S)
            if lab:
                n[0] += 1
                out.append(f"{lab.group(1).strip()} {lab.group(2).strip()}")
            else:
                out.append(raw)
        return "\n\n" + "\n\n".join(out) + "\n\n"

    s = re.sub(r"\\begin\{description\}(.*?)\\end\{description\}", one, s, flags=re.S)
    return s, n[0]


def swap_pdf_figures(s):
    """Use the .png twin wherever one exists, so Word can display it."""
    swapped = []

    def one(m):
        path = m.group(2)
        if not path.lower().endswith(".pdf"):
            return m.group(0)
        png = re.sub(r"\.pdf$", ".png", path, flags=re.I)
        if os.path.exists(os.path.join(ROOT, "manuscript", png.lstrip("./"))):
            swapped.append(os.path.basename(png))
            return m.group(1) + png + "}"
        return m.group(0)

    s = re.sub(r"(\\includegraphics(?:\[[^\]]*\])?\{)([^}]+)\}", one, s)
    return s, swapped


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", default=None)
    a = ap.parse_args()
    out = a.out or os.path.join(
        ROOT, "manuscript", f"main1_{datetime.date.today():%Y-%m-%d}.docx")

    num, aux = load_numbers()
    s = open(TEX, encoding="utf8").read()

    s, n_refs = resolve_refs(s, num)
    s, eqs = number_equations(s, num)
    s, caps = number_captions(s, num)
    s, items = flatten_description_lists(s)
    s, figs = swap_pdf_figures(s)

    print(f"  numbering    : {aux}  ({len(num)} labels)")
    print(f"  refs resolved: {n_refs}")
    print(f"  equations    : {', '.join(eqs) or 'none'}")
    print(f"  captions     : {len(caps)} numbered")
    print(f"  definitions  : {items} symbol labels kept")
    print(f"  pdf -> png   : {', '.join(figs) or 'none'}")
    leftover = len(re.findall(r"\\ref\{", s))
    if leftover:
        print(f"  WARNING: {leftover} unresolved \\ref remain")

    tmp = tempfile.NamedTemporaryFile("w", suffix=".tex", dir=os.path.join(ROOT, "manuscript"),
                                      delete=False, encoding="utf8")
    tmp.write(s)
    tmp.close()
    try:
        cmd = ["pandoc", os.path.basename(tmp.name), "--from=latex",
               f"--bibliography={os.path.basename(BIB)}", "--citeproc",
               "--resource-path=.:./Figures2", "-o", os.path.abspath(out)]
        if os.path.exists(REF):
            cmd.insert(-2, f"--reference-doc={os.path.basename(REF)}")
        r = subprocess.run(cmd, cwd=os.path.join(ROOT, "manuscript"),
                           capture_output=True, text=True)
        if r.returncode:
            sys.exit("pandoc failed:\n" + r.stderr[:1500])
    finally:
        os.unlink(tmp.name)

    print(f"\n  written: {os.path.relpath(out, ROOT)}  "
          f"({os.path.getsize(out) / 1e6:.1f} MB)")


if __name__ == "__main__":
    main()
