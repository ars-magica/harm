#! /usr/bin/env python3
# (C) 2026: Hans Georg Schaathun <georg@schaathun.net>
#
# Convert the spell database from CSV (spells.csv) to YAML, and expand
# it with spells harvested from the Project: Redcap page
#   Ars Magica Definitive Edition, Chapter Nine: Spells
#   https://www.redcap.org/page/Ars_Magica_Definitive_Edition,_Chapter_Nine:_Spells
#
# The output is a YAML list of spell records, matching the FromJSON
# instance of ArM.Trait.SpellRecord.SpellRecord.  Existing spells from
# the CSV file are kept, including any extra data (requisites, page
# references), and spells harvested from Redcap are only added if they
# are not already present.  Spell names are compared ignoring case,
# punctuation, and a leading article.
#
# Usage: harvest_spells.py <spells.csv> <redcap.md> <spells.yaml>

import csv
import re
import sys

TECHS = ["Creo", "Intellego", "Muto", "Perdo", "Rego"]
FORMS = ["Animal", "Aquam", "Auram", "Corpus", "Herbam", "Ignem",
         "Imaginem", "Mentem", "Terram", "Vim"]
code2tech = {"Cr": "Creo", "In": "Intellego", "Mu": "Muto",
             "Pe": "Perdo", "Re": "Rego"}
code2form = {"An": "Animal", "Aq": "Aquam", "Au": "Auram", "Co": "Corpus",
             "He": "Herbam", "Ig": "Ignem", "Im": "Imaginem",
             "Me": "Mentem", "Te": "Terram", "Vi": "Vim"}


def clean(s):
    """Remove markdown backslash escapes and trailing whitespace."""
    s = re.sub(r"\\([\\`*_{}\[\]()#+!|>-])", r"\1", s)
    return s.strip()


def norm(name):
    """Normalise a spell name for comparison."""
    n = name.lower().strip()
    n = re.sub(r"^(the|a) ", "", n)
    n = re.sub(r"[^a-z0-9]", "", n)
    return n


# ** CSV input

def csv_codes(field, table):
    """Split a semicolon-separated list of technique/form codes."""
    return [table[c.strip()] for c in field.split(";") if c.strip()]


def read_csv(filename):
    entries = []
    with open(filename, newline="") as f:
        for row in csv.reader(f):
            row += [""] * (15 - len(row))
            e = {}
            e["spell"] = row[0].strip()
            e["technique"] = code2tech[row[2].strip()]
            req = csv_codes(row[3], code2tech)
            if req:
                e["techniqueReq"] = req
            e["form"] = code2form[row[4].strip()]
            req = csv_codes(row[5], code2form)
            if req:
                e["formReq"] = req
            if row[6].strip():
                e["level"] = int(row[6])
            e["range"] = row[7].strip()
            e["duration"] = row[8].strip()
            e["target"] = row[9].strip()
            sp = [c.strip() for c in row[10].split(";") if c.strip()]
            if sp:
                e["specialSpell"] = sp
            if row[11].strip():
                e["description"] = [clean(row[11])]
            if row[12].strip():
                e["design"] = clean(row[12])
            if row[13].strip():
                e["comment"] = [clean(row[13])]
            if row[14].strip():
                e["cite"] = row[14].strip()
            entries.append(e)
    return entries


# ** Redcap markdown input

def parse_rdt(line):
    """Parse the 'R: ..., D: ..., T: ...' line of a spell entry."""
    def grab(label):
        m = re.search(label + r":\s*([A-Za-z][a-z.]*)", line)
        return m.group(1).rstrip(".") if m else None
    return grab("R"), grab("D"), grab("T"), "Ritual" in line


def read_redcap(filename):
    """Harvest spell records from the Redcap markdown page.

    The page is organised as one section per Form, one subsection per
    Technique, one subsubsection per spell level, and one paragraph per
    spell.  Some headings on the page use the wrong level or contain
    typos, so the section structure is recognised by the heading text.
    """
    entries = []
    form = None
    tech = None
    level = None
    lines = open(filename).read().split("\n")
    i = 0
    while i < len(lines):
        line = lines[i]
        if line.startswith("#"):
            head = line.lstrip("#").strip()
            if head in [f + " Spells" for f in FORMS]:
                form = head[:-7]
                tech = None
            elif re.match(r"^(%s) \w+ (Spells|Svells)$" % "|".join(TECHS), head):
                tech = head.split()[0]
                level = None
            elif re.match(r"^LEVEL \d+$", head):
                level = int(head[6:])
            elif head == "GENERAL":
                level = None
            elif re.match(r"^(%s) \w+ Guidelines$" % "|".join(TECHS), head):
                pass  # guideline section, not a spell
            elif tech is not None and form is not None:
                # A spell heading: collect the body up to the next heading.
                name = head
                body = []
                j = i + 1
                while j < len(lines) and not lines[j].startswith("#"):
                    body.append(lines[j])
                    j += 1
                e = {"spell": clean(name), "technique": tech, "form": form}
                if level is not None:
                    e["level"] = level
                nonempty = [l.strip() for l in body if l.strip()]
                if nonempty:
                    rdt = parse_rdt(nonempty[0])
                    r, d, t, ritual = rdt
                    if r:
                        e["range"] = r
                    if d:
                        e["duration"] = d
                    if t:
                        e["target"] = t
                    if ritual:
                        e["specialSpell"] = ["Ritual"]
                    design = [clean(l) for l in nonempty[1:] if l.startswith("(")]
                    desc = [clean(l) for l in nonempty[1:] if not l.startswith("(")]
                    if desc:
                        e["description"] = [" ".join(desc)]
                    if design:
                        e["design"] = " ".join(design)
                e["cite"] = "[Redcap:DE9]"
                entries.append(e)
        i += 1
    return entries


# ** YAML output

FIELDS = ["level", "technique", "techniqueReq", "form", "formReq",
          "range", "duration", "target", "specialSpell",
          "description", "design", "comment", "cite"]


def quote(s):
    """Render a string as a double-quoted YAML scalar."""
    s = s.replace("\\", "\\\\").replace('"', '\\"')
    s = s.replace("\n", " ")
    return '"' + s + '"'


def write_yaml(filename, entries):
    out = ["# Spell database for harm.",
           "# Converted from spells.csv and expanded with spells from",
           "#   https://www.redcap.org/page/Ars_Magica_Definitive_Edition,_Chapter_Nine:_Spells",
           "# The format matches spell objects in the other YAML files;",
           "# see ArM.Trait.SpellRecord for the record fields.",
           ""]
    for e in entries:
        out.append("- spell: " + quote(e["spell"]))
        for f in FIELDS:
            if f not in e:
                continue
            v = e[f]
            if isinstance(v, list):
                out.append("  " + f + ":")
                for x in v:
                    out.append("  - " + quote(str(x)))
            elif isinstance(v, int):
                out.append("  " + f + ": " + str(v))
            else:
                out.append("  " + f + ": " + quote(str(v)))
    out.append("")
    with open(filename, "w") as f:
        f.write("\n".join(out))


# ** Main

def main():
    if len(sys.argv) != 4:
        print("Usage: harvest_spells.py <spells.csv> <redcap.md> <spells.yaml>")
        sys.exit(1)
    old = read_csv(sys.argv[1])
    harvested = read_redcap(sys.argv[2])

    known = {norm(e["spell"]): e for e in old}
    added, skipped, enriched = [], [], []
    for e in harvested:
        k = norm(e["spell"])
        if k in known:
            o = known[k]
            filled = [f for f in ["range", "duration", "target",
                                  "specialSpell", "description", "design"]
                      if f in e and f not in o]
            for f in filled:
                o[f] = e[f]
            if filled:
                enriched.append((o["spell"], filled))
            skipped.append((e["spell"], known[k]["spell"]))
        else:
            known[k] = e
            added.append(e)

    entries = old + added
    write_yaml(sys.argv[3], entries)

    print(f"CSV spells:     {len(old)}")
    print(f"Harvested:      {len(harvested)}")
    print(f"Skipped dupes:  {len(skipped)}")
    print(f"Enriched:       {len(enriched)}")
    print(f"Added:          {len(added)}")
    print(f"Total written:  {len(entries)}")
    for a, b in skipped:
        print(f"  duplicate: {a!r} == {b!r}")
    for a, fs in enriched:
        print(f"  enriched {a!r} with {fs}")


if __name__ == "__main__":
    main()
