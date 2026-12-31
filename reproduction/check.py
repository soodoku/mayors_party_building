"""Read Cambridge's printed estimates with Poppler and check contrasts."""

import csv
import hashlib
import re
import subprocess
from pathlib import Path

DATA = Path("data")
OUT = Path("reproduction/results")
DATA.mkdir(exist_ok=True)
OUT.mkdir(exist_ok=True)


def source(index, url, digest):
    pdf = DATA / f"{index}.pdf"
    if not pdf.exists():
        subprocess.run(["curl", "-fsSL", url, "-o", str(pdf)], check=True)
    if hashlib.sha256(pdf.read_bytes()).hexdigest() != digest:
        raise ValueError(f"Check changed or incomplete PDF {pdf}")
    return subprocess.check_output(
        ["pdftotext", "-layout", str(pdf), "-"], text=True
    )


def save(filename, header, rows):
    with (OUT / filename).open("w", newline="") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(header.split())
        writer.writerows(rows)


appendix = source(
    0,
    "https://static.cambridge.org/content/id/urn%3Acambridge.org%3Aid"
    "%3Aarticle%3AS0003055423001168/resource/name/S0003055423001168sup001.pdf",
    "dda5b1c833b06b864d760f4d6f703a4fcc266825c070876421af2dd14453ac8d",
)
paper = source(
    1,
    "https://www.cambridge.org/core/services/aop-cambridge-core/content/"
    "view/6F983B4F7AE5CDC5BB8352FD4D22A0B1/S0003055423001168a.pdf/"
    "descriptive-representation-and-party-building-evidence-from-"
    "municipal-governments-in-brazil.pdf",
    "0f3342c8c50e85839229ebd39e34b0602356b015139afeba299e7ec073d77751",
)
assert all(
    x in paper for x in ["MaleVoters", "FemaleVoters", "8 percentage points"]
)
rows = []
for i, count in enumerate([4, 6, 4, 4, 4], 1):
    section = appendix.split(f"TABLE C.{i}.")[1].split("TABLE ")[0]
    matches = re.findall(
        r"^\s*([A-Za-z ,]+?)\s+(-?[\d.]+)\s+\[(-?[\d.]+),\s*"
        r"(-?[\d.]+)\]\s+([\d.]+)\s+([\d.]+)\s+(\d+)\s*$",
        section,
        re.M,
    )
    assert len(matches) == count, (i, matches)
    rows.extend([[f"C.{i}", *values] for values in matches])
save("rd.csv", "table model estimate low high p bandwidth n", rows)


def estimate(index):
    return float(rows[index][2])


def fmt(value):
    return f"{value:.3f}"


# Correlation extremes bound Wald half-widths under symmetric normal CIs.
pairs = []
for a, b in [
    (0, 1),
    (2, 3),
    (4, 5),
    (6, 7),
    (8, 9),
    (12, 13),
    (15, 14),
    (19, 18),
]:
    widths = [(float(rows[k][4]) - float(rows[k][3])) / 2 for k in (a, b)]
    pairs.append(
        [
            rows[a][0],
            rows[a][1],
            rows[b][1],
            fmt(estimate(a) - estimate(b)),
            fmt(abs(widths[0] - widths[1])),
            fmt(sum(widths)),
        ]
    )
save(
    "contrasts.csv",
    "table first second first_minus_second min_half max_half",
    pairs,
)
assert rows[0][-2:] != rows[2][-2:]
scenarios = []
for s in [0.45, 0.50, 0.55]:
    women = estimate(0) - s * estimate(2)
    men = women + estimate(2)
    assert abs(s * men + (1 - s) * women - estimate(0)) < 1e-9
    scenarios.append([s, round(women, 4), round(men, 4)])
save("hypothetical.csv", "male_voter_share women men", scenarios)

section = appendix.split("TABLE J.1.")[1].split("Municipality Fixed")[0]
lines = [re.findall(r"\d+\.\d{3}", line) for line in section.splitlines()]
female, se_f, male, se_m = [[float(x) for x in v] for v in lines if v]
assert all(len(v) == 4 for v in [female, male, se_f, se_m])
for v in [female, male]:
    assert abs(v[0] - (v[3] - v[2])) < 1e-9
did = []
for i, name in enumerate(["gap", "total", "women", "men"]):
    did.append(
        [
            name,
            female[i],
            male[i],
            fmt(female[i] - male[i]),
            se_f[i],
            se_m[i],
            fmt(1.96 * (se_f[i] + se_m[i])),
        ]
    )
save(
    "did.csv", "outcome female male difference female_se male_se max_half", did
)
