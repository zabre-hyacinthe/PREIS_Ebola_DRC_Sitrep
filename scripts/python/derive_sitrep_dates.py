# -*- coding: utf-8 -*-
"""derive_sitrep_dates.py - date de chaque SitRep INSP a partir de sources OFFICIELLES recoupees (PREIS Ebola).

Probleme resolu : 03_analyse_consolidee.R ne connaissait que des dates ancrees a la main (SitRep 1-35 et 113) +
registry$date_raw (vide pour les SitReps recents) ; tous les SitReps > 113 recevaient donc la meme date
('extrapolated_unreliable', 4 sept.) et les courbes du dashboard etaient ecrasees sur un seul jour.

Sources, par SitRep (aucune interpolation, aucune estimation ici) :
  registry.sitrep_date (ISO) ; registry.date_raw (jj-mm-aaaa) ; date dans post_url ; date dans pdf_url (jj-mm-aaaa ou jj_mm_aaaa) ;
  (page et PDF sont deux sources distinctes : une page dont le titre contredit le nom du PDF est SIGNALEE, pas tranchee) ;
  etat du moniteur : sitrep_date (ISO).
Regles : si deux sources se contredisent -> SitRep EXCLU et signale (jamais corrige en silence) ;
         date hors plage (avant 2026-05-01 ou apres demain) -> exclue et signalee ;
         date qui recule par rapport a un SitRep de numero inferieur -> exclue et signalee.
Sorties : data/final/sitrep_dates_derived.csv (sitrep_no,date,sources,n_sources) ; data/final/sitrep_dates_qc.csv (anomalies).
Les SitReps sans date restent sans date ici : R les traite comme avant (interpolation entre points reels, marquee 'interpolated').
Usage : python3 derive_sitrep_dates.py [--registry P] [--state P] [--out P] [--qc P] [--today AAAA-MM-JJ]
Bibliotheque standard uniquement ; code de sortie 0 meme si des anomalies (elles sont dans le QC) ; 1 si entrees illisibles.
"""
import argparse, csv, datetime as dt, re, sys

URL_RX = re.compile(r"(?<!\d)(\d{2})[-_](\d{2})[-_](20\d{2})(?!\d)")
MIN_DATE = dt.date(2026, 5, 1)

def iso(s):
    try: return dt.date.fromisoformat((s or "").strip()[:10])
    except Exception: return None

def dmy(s):
    try: return dt.datetime.strptime((s or "").strip(), "%d-%m-%Y").date()
    except Exception: return None

def url_date(s):
    m = URL_RX.search(s or "")
    if not m: return None
    try: return dt.date(int(m.group(3)), int(m.group(2)), int(m.group(1)))
    except ValueError: return None

def read(path):
    with open(path, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))

def derive(registry_rows, state_rows, today):
    cand = {}   # no -> {source: set(dates)}
    def add(n, src, d):
        if d: cand.setdefault(n, {}).setdefault(src, set()).add(d)
    for x in registry_rows:
        s = (x.get("sitrep_no") or "").strip()
        if not s.isdigit(): continue
        n = int(s)
        add(n, "registry_sitrep_date", iso(x.get("sitrep_date")))
        add(n, "registry_date_raw", dmy(x.get("date_raw")))
        add(n, "post_url", url_date(x.get("post_url")))
        add(n, "pdf_url", url_date(x.get("pdf_url")))
    for x in state_rows:
        s = (x.get("sitrep_no") or "").strip()
        if s.isdigit(): add(int(s), "monitor_state", iso(x.get("sitrep_date")))
    ok, qc = {}, []
    for n in sorted(cand):
        alld = set().union(*cand[n].values())
        srcs = sorted(cand[n])
        if len(alld) > 1:
            qc.append((n, "conflit_sources", ";".join("%s=%s" % (k, "/".join(sorted(map(str, v)))) for k, v in sorted(cand[n].items()))))
            continue
        d = next(iter(alld))
        if d < MIN_DATE or d > today + dt.timedelta(days=1):
            qc.append((n, "date_hors_plage", str(d))); continue
        ok[n] = (d, srcs)
    prev = None
    for n in sorted(ok):          # monotonie : un numero superieur ne peut pas etre plus ancien
        d = ok[n][0]
        if prev and d < prev[1]:
            qc.append((n, "date_recule", "%s < %s (SitRep %d)" % (d, prev[1], prev[0])))
            del ok[n]; continue
        prev = (n, d)
    return ok, qc

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--registry", default="data/final/sitrep_registry.csv")
    ap.add_argument("--state", default="data/monitor_state/preis_sitrep_email_state.csv")
    ap.add_argument("--out", default="data/final/sitrep_dates_derived.csv")
    ap.add_argument("--qc", default="data/final/sitrep_dates_qc.csv")
    ap.add_argument("--today", default=None)
    a = ap.parse_args()
    today = iso(a.today) if a.today else dt.datetime.utcnow().date()
    try:
        reg = read(a.registry)
    except Exception as e:
        print("ERREUR : registre illisible (%s)" % type(e).__name__); return 1
    try:
        st = read(a.state)
    except Exception:
        st = []
        print("info : etat du moniteur absent ou illisible, ignore")
    ok, qc = derive(reg, st, today)
    with open(a.out, "w", encoding="utf-8", newline="") as f:
        w = csv.writer(f); w.writerow(["sitrep_no", "date", "sources", "n_sources"])
        for n in sorted(ok): w.writerow([n, ok[n][0].isoformat(), "+".join(ok[n][1]), len(ok[n][1])])
    with open(a.qc, "w", encoding="utf-8", newline="") as f:
        w = csv.writer(f); w.writerow(["sitrep_no", "anomalie", "detail"])
        for r in qc: w.writerow(r)
    print("derive_sitrep_dates : %d date(s) retenue(s), %d anomalie(s) (voir %s)" % (len(ok), len(qc), a.qc))
    return 0

if __name__ == "__main__":
    sys.exit(main())
