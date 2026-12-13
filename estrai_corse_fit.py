###################################
# Data extraction from my Strava export (run once, before the R script)
# Input:  activities.csv and the folder activities/ (.fit.gz files) of the export
# Output: corse_2026_elenco.csv   one row per 2026 run (date, km, minutes, climb in m/km,
#                                 weather temperature in C), with the reason if excluded
#         corse_2026_secondi.csv  one row per second of the kept runs:
#                                 id, t (s from start), fc (bpm), vel (m/s),
#                                 alt (barometric altitude, m), dist (distance, m)
# No GPS positions are written.
# Usage: python3 estrai_corse_fit.py activities.csv activities/
# Needs: pip install fitdecode
###################################
import sys, csv, gzip, io, datetime
import fitdecode

file_csv, cartella = sys.argv[1], sys.argv[2]

# read the list of activities (some column names appear twice: take the right one)
righe = list(csv.reader(open(file_csv, encoding="utf-8")))
h = righe[0]
def col(nome, k=0):
    return [i for i, x in enumerate(h) if x == nome][k]
c_id, c_data, c_nome, c_tipo, c_file = col("Activity ID"), col("Activity Date"), col("Activity Name"), col("Activity Type"), col("Filename")
c_dist, c_mov, c_gain, c_tag = col("Distance", 1), col("Moving Time"), col("Elevation Gain"), col("Tag")
c_temp = col("Weather Temperature")


def leggi_fit(path):
    # records (time, heart rate, speed, altitude, distance) and whether a chest strap was connected
    rec, fascia = [], False
    with gzip.open(path, "rb") as f:
        dati = f.read()
    with fitdecode.FitReader(io.BytesIO(dati)) as fit:
        for fr in fit:
            if not isinstance(fr, fitdecode.FitDataMessage):
                continue
            g = lambda n: fr.get_value(n) if fr.has_field(n) else None
            if fr.name == "device_info":
                # strap via ANT+ (heart_rate device) or via Bluetooth
                if g("source_type") == "antplus" and g("antplus_device_type") == "heart_rate":
                    fascia = True
                if g("source_type") == "bluetooth_low_energy":
                    fascia = True
            if fr.name == "record" and g("timestamp") is not None:
                v = g("enhanced_speed")
                if v is None:
                    v = g("speed")
                a = g("enhanced_altitude")
                if a is None:
                    a = g("altitude")
                rec.append((g("timestamp").timestamp(), g("heart_rate"), v, a, g("distance")))
    return rec, fascia


elenco, secondi = [], []
for r in righe[1:]:
    data = datetime.datetime.strptime(r[c_data], "%b %d, %Y, %I:%M:%S %p")
    if data.year != 2026 or r[c_tipo] not in ("Run", "Virtual Run"):
        continue
    km = float(r[c_dist] or 0) / 1000
    dplus = round(float(r[c_gain]) / km, 1) if r[c_gain] and km > 0 else ""
    nome = r[c_nome].lower()
    riga = dict(id=r[c_id], data=data.strftime("%Y-%m-%d"), km=round(km, 2),
                minuti=round(float(r[c_mov] or 0) / 60, 1), dislivello_m_km=dplus,
                temp=r[c_temp], fascia="", escluso="")
    # exclusion rules (in this order)
    if r[c_tipo] == "Virtual Run":
        riga["escluso"] = "virtual run (Zwift)"
    elif not r[c_file]:
        riga["escluso"] = "no file (manual entry)"
    elif "tapis" in nome:
        riga["escluso"] = "treadmill"
    elif "leger" in nome:
        riga["escluso"] = "Leger shuttle test"
    elif "offroad" in r[c_tag] or (dplus != "" and dplus > 15):
        riga["escluso"] = "trail or climb > 15 m/km"
    elif not r[c_file].endswith(".fit.gz"):
        riga["escluso"] = "not recorded with the watch"
    if riga["escluso"] == "":
        rec, fascia = leggi_fit(f"{cartella}/{r[c_file].split('/')[-1]}")
        riga["fascia"] = "yes" if fascia else "no"
        if not fascia:
            riga["escluso"] = "no chest strap (wrist heart rate)"
        else:
            t0 = rec[0][0]
            for ts, fc, v, a, dd in rec:
                if fc is not None and v is not None and a is not None and dd is not None:
                    secondi.append((r[c_id], round(ts - t0), fc, round(v, 3), round(a, 1), round(dd, 1)))
    elenco.append(riga)

with open("corse_2026_elenco.csv", "w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=list(elenco[0].keys()))
    w.writeheader()
    w.writerows(elenco)
with open("corse_2026_secondi.csv", "w", newline="") as f:
    w = csv.writer(f)
    w.writerow(["id", "t", "fc", "vel", "alt", "dist"])
    w.writerows(secondi)
tenute = [x for x in elenco if x["escluso"] == ""]
print(len(elenco), "runs in 2026,", len(tenute), "kept,", len(secondi), "seconds")
