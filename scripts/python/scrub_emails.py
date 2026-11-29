#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""scrub_emails.py - masque les adresses e-mail dans les fichiers de donnees (depot public PREIS).

Usage : python3 scripts/python/scrub_emails.py [--check] DOSSIER_OU_FICHIER [...]
  sans --check : remplace chaque adresse par <EMAIL> (idempotent, octets conserves ailleurs) ; n'affiche que des compteurs.
  --check      : n'ecrit rien ; code de sortie 1 si au moins une adresse est trouvee (garde locale ou CI).
Ignore : noms contenant 'recipient' ou 'sent_log', binaires, fichiers > 50 Mo. Extensions : csv, tsv, txt, json.
Aucune adresse n'est jamais affichee.
"""
import pathlib, re, sys

RX = re.compile(rb"[A-Za-z0-9._%+-]+@[A-Za-z0-9-]+(?:\.[A-Za-z0-9-]+)*\.[A-Za-z]{2,}")
EXT = {".csv", ".tsv", ".txt", ".json"}
SKIP_NAME = ("recipient", "sent_log")
MAX_BYTES = 50_000_000


def iter_files(paths):
    for p in paths:
        if p.is_file():
            yield p
        elif p.is_dir():
            for f in sorted(p.rglob("*")):
                if f.is_file():
                    yield f


def wanted(f):
    name = f.name.lower()
    return f.suffix.lower() in EXT and not any(s in name for s in SKIP_NAME)


def main(argv):
    check = "--check" in argv
    paths = [pathlib.Path(a) for a in argv if a != "--check"]
    if not paths:
        print("usage : scrub_emails.py [--check] DOSSIER_OU_FICHIER ...")
        return 2
    touched, total, seen = [], 0, 0
    for f in iter_files(paths):
        if not wanted(f):
            continue
        try:
            if f.stat().st_size > MAX_BYTES:
                continue
            data = f.read_bytes()
        except OSError:
            continue
        if b"\x00" in data[:4096]:
            continue
        seen += 1
        new, n = RX.subn(b"<EMAIL>", data)
        if n:
            total += n
            touched.append(str(f))
            if not check:
                f.write_bytes(new)
    verb = "trouvee(s)" if check else "masquee(s)"
    print("scrub_emails : %d adresse(s) %s dans %d fichier(s) (%d fichiers examines)" % (total, verb, len(touched), seen))
    for t in touched[:10]:
        print("  - " + t)
    if len(touched) > 10:
        print("  ... et %d autre(s)" % (len(touched) - 10))
    return 1 if (check and total) else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
