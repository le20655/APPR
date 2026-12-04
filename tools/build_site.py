#!/usr/bin/env python3
"""Zgradi site/index.html iz resitve/*.R, kviz/*.R in zapiski/*.md.

Zagon:  python3 tools/build_site.py
Potrebuje: pip install markdown
"""
import json
import re
from pathlib import Path

import markdown

KOREN = Path(__file__).resolve().parent.parent
PREDLOGA = KOREN / "tools" / "predloga.html"
IZHOD = KOREN / "site" / "index.html"

VIRI = [
    ("resitve", "*.R", "vaja"),
    ("kviz", "*.R", "kviz"),
    ("zapiski", "*.md", "zapiski"),
]

NI_FUNKCIJA = {"if", "for", "while", "function", "return", "switch", "repeat"}
RE_FUNKCIJA = re.compile(r"(?<![\w.$@])((?:[A-Za-z][\w.]*::)?[A-Za-z.][\w.]*)\s*\(")
RE_TEME = re.compile(r"^#?\s*teme:\s*(.+)$", re.MULTILINE)


def funkcije_v_kodi(koda: str) -> dict:
    """Vrne {funkcija: [stevilke vrstic]} za vse klice funkcij v kodi."""
    najdene: dict[str, list[int]] = {}
    for st, vrstica in enumerate(koda.splitlines(), start=1):
        brez_komentarja = re.sub(r"#.*$", "", odstrani_nize(vrstica))
        for m in RE_FUNKCIJA.finditer(brez_komentarja):
            ime = m.group(1).split("::")[-1]
            if ime in NI_FUNKCIJA:
                continue
            najdene.setdefault(ime, [])
            if st not in najdene[ime]:
                najdene[ime].append(st)
    return najdene


def odstrani_nize(vrstica: str) -> str:
    return re.sub(r'"(?:[^"\\]|\\.)*"|\'(?:[^\'\\]|\\.)*\'', '""', vrstica)


def preberi_r(pot: Path, vrsta: str) -> dict:
    besedilo = pot.read_text(encoding="utf-8")
    vrstice = besedilo.splitlines()
    naslov = vrstice[0].lstrip("# ").strip() if vrstice else pot.stem
    teme_m = RE_TEME.search(besedilo)
    teme = [t.strip() for t in teme_m.group(1).split(",")] if teme_m else []

    navodilo, koda, zacetek = "", besedilo, 1
    if "# REŠITEV" in besedilo:
        # prikaz kode se začne pri prvi vrstici, ki ni komentar (npr. source(...))
        zacetek = next(i for i, v in enumerate(vrstice, 1) if v.strip() and not v.startswith("#"))
        glava, _, telo = besedilo.partition("# REŠITEV")
        navodilo = "\n".join(
            re.sub(r"^# ?", "", v) for v in glava.splitlines()[1:]
            if v.startswith("#") and not RE_TEME.match(v)
        ).strip()
        koda = besedilo
    return {
        "id": f"{vrsta}-{pot.stem}",
        "vrsta": "pomožno" if pot.stem.startswith("_") else vrsta,
        "datoteka": f"{pot.parent.name}/{pot.name}",
        "naslov": naslov,
        "teme": teme,
        "navodilo": navodilo,
        "koda": koda,
        "zacetek": zacetek,
        "html": "",
        "funkcije": funkcije_v_kodi(koda),
    }


def preberi_md(pot: Path, vrsta: str) -> dict:
    besedilo = pot.read_text(encoding="utf-8")
    naslov = besedilo.splitlines()[0].lstrip("# ").strip()
    teme_m = RE_TEME.search(besedilo)
    teme = [t.strip() for t in teme_m.group(1).split(",")] if teme_m else []
    telo = RE_TEME.sub("", besedilo, count=1)
    telo = "\n".join(telo.splitlines()[1:])
    bloki = re.findall(r"```r\n(.*?)```", besedilo, flags=re.DOTALL)
    koda = "\n".join(bloki)
    return {
        "id": f"{vrsta}-{pot.stem}",
        "vrsta": vrsta,
        "datoteka": f"{pot.parent.name}/{pot.name}",
        "naslov": naslov,
        "teme": teme,
        "navodilo": "",
        "koda": koda,
        "zacetek": 1,
        "html": markdown.markdown(telo, extensions=["tables", "fenced_code"]),
        "funkcije": funkcije_v_kodi(koda),
    }


def main() -> None:
    dokumenti = []
    for mapa, vzorec, vrsta in VIRI:
        for pot in sorted((KOREN / mapa).glob(vzorec)):
            beri = preberi_md if pot.suffix == ".md" else preberi_r
            dokumenti.append(beri(pot, vrsta))

    vrstni_red = {"zapiski": 0, "kviz": 1, "vaja": 2, "pomožno": 3}
    naravno = lambda t: [int(x) if x.isdigit() else x for x in re.split(r"(\d+)", t)]
    dokumenti.sort(key=lambda d: (vrstni_red[d["vrsta"]], naravno(d["datoteka"])))

    podatki = json.dumps(dokumenti, ensure_ascii=False).replace("</", "<\\/")
    html = PREDLOGA.read_text(encoding="utf-8").replace("/*__PODATKI__*/[]", podatki)
    IZHOD.parent.mkdir(exist_ok=True)
    IZHOD.write_text(html, encoding="utf-8")
    st_funkcij = len({f for d in dokumenti for f in d["funkcije"]})
    print(f"{IZHOD.relative_to(KOREN)}: {len(dokumenti)} dokumentov, {st_funkcij} funkcij")


if __name__ == "__main__":
    main()
