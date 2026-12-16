#!/usr/bin/env python3
"""Read a lean4export NDJSON stream (format 3.1.0) for scripts/proofs/external.sh.

  export_inventory.py meta FILE            lean version, exporter version, format version
  export_inventory.py theorems FILE        every exported theorem's name (encoded), one per line
  export_inventory.py axioms FILE          every exported axiom's name (encoded), one per line
  export_inventory.py names FILE           every exported declaration's name (encoded), one per line
  export_inventory.py count FILE           "RECORDS CONSTANTS": the stream's declaration records (an
                                           inductive block is one) and the constants they declare
                                           (each type, constructor and recursor of a block is one)
  export_inventory.py encode FILE          every name of the stream's name table (encoded), one per line
  export_inventory.py decls FILE           every exported declaration in the canonical declaration
                                           form theorems.lean renders (PROOF_MODE=decls)
  export_inventory.py swap FILE A B OUT    copy FILE to OUT with the later of theorems A/B (encoded)
                                           given the earlier's proof; prints "RECEIVER DONOR" dotted,
                                           then both encoded

`swap` is the hostile control: the receiver keeps its statement, the proof it is given proves the
donor's. A checker that accepts the result is not checking the proofs it is handed.
"""
import json
import sys


def record_lines(path):
    with open(path, "rb") as f:
        for line in f:
            line = line.strip()
            if line:
                yield line


def refuse(why):
    """Refuse the stream, naming why (every refusal goes through here: exit 1, never a traceback)."""
    sys.exit(f"export_inventory.py: {why}")


def unique_keys(pairs):
    """An object's keys, each once: with a repeated key, readers that keep the first and readers that
    keep the last would read different records, so the stream is refused."""
    d = dict(pairs)
    if len(d) != len(pairs):
        refuse(f"a record repeats a key: {[k for k, _ in pairs]}")
    return d


def define(table, kind, i):
    """The index a name, level or expression record defines: a JSON integer (not a boolean, not a
    float such as 1.0, which Python's dict would identify with 1), not negative, defined once. A
    reader keeping the first and one keeping the last definition of an index would read different
    streams."""
    if type(i) is not int or i < 0:
        refuse(f"{kind} index {i!r} is not a natural number")
    if i in table:
        refuse(f"{kind} index {i} is defined twice")
    return i


# What each record kind holds (format 3.1.0): REF a reference (a name, level or expression index),
# [X] a list of X, (X, X) a list of exactly two, a dict an object with exactly those keys,
# HINTS a definition's reducibility hints, ANY a value not checked here.
REF, HINTS, ANY = "reference", "hints", "any"
CONST = {"name": REF, "levelParams": [REF], "type": REF}
BINDER = {"name": REF, "type": REF, "body": REF, "binderInfo": ANY}
KINDS = {
    "in": {"str": {"pre": REF, "str": ANY}, "num": {"pre": REF, "i": ANY}},
    "il": {"succ": REF, "max": (REF, REF), "imax": (REF, REF), "param": REF},
    "ie": {"bvar": ANY, "natVal": ANY, "strVal": ANY, "sort": REF,
           "const": {"name": REF, "us": [REF]}, "app": {"fn": REF, "arg": REF},
           "lam": BINDER, "forallE": BINDER,
           "letE": {"name": REF, "type": REF, "value": REF, "body": REF, "nondep": ANY},
           "proj": {"typeName": REF, "idx": ANY, "struct": REF}, "mdata": {"data": ANY, "expr": REF}},
    None: {"meta": {"exporter": {"name": ANY, "version": ANY}, "lean": {"version": ANY, "githash": ANY},
                    "format": {"version": ANY}},
           "axiom": CONST | {"isUnsafe": ANY},
           "def": CONST | {"value": REF, "hints": HINTS, "safety": ANY, "all": [REF]},
           "thm": CONST | {"value": REF, "all": [REF]},
           "opaque": CONST | {"value": REF, "all": [REF], "isUnsafe": ANY},
           "quot": CONST | {"kind": ANY},
           "inductive": {
               "types": [CONST | {"numParams": ANY, "numIndices": ANY, "all": [REF], "ctors": [REF],
                                  "numNested": ANY, "isRec": ANY, "isReflexive": ANY, "isUnsafe": ANY}],
               "ctors": [CONST | {"induct": REF, "cidx": ANY, "numParams": ANY, "numFields": ANY,
                                  "isUnsafe": ANY}],
               "recs": [CONST | {"all": [REF], "numParams": ANY, "numIndices": ANY, "numMotives": ANY,
                                 "numMinors": ANY, "k": ANY, "isUnsafe": ANY,
                                 "rules": [{"ctor": REF, "nfields": ANY, "rhs": REF}]}]}},
}
# kind -> (the keys of its record, the form of its value)
SHAPES = {kind: ({kind} if index is None else {index, kind}, form)
          for index, kinds in KINDS.items() for kind, form in kinds.items()}


def check(kind, form, v):
    """Refuse a value not of its form. A reference is a JSON integer: Python's dict would identify
    true and 1.0 with 1."""
    if form is REF:
        if type(v) is not int or v < 0:
            refuse(f"{kind} record: the reference {v!r} is not a natural number")
    elif form is HINTS:
        if type(v) is str:
            if v not in ("opaque", "abbrev"):
                refuse(f"{kind} record: {v!r} is not a reducibility hint")
        else:
            check(kind, {"regular": ANY}, v)
    elif type(form) in (list, tuple):
        if type(v) is not list or type(form) is tuple and len(v) != len(form):
            refuse(f"{kind} record: {v!r} is not a list of its form")
        for x in v:
            check(kind, form[0], x)         # a pair's two forms are the same
    elif type(form) is dict:
        if type(v) is not dict:
            refuse(f"{kind} record: {v!r} is not an object")
        if v.keys() != form.keys():
            refuse(f"{kind} record: holds the keys {sorted(v)}, not {sorted(form)}")
        for k, x in v.items():
            check(kind, form[k], x)


def load(line):
    """A record, of exactly its kind's shape: a reader looking only for the keys it needs would take
    a record of two kinds for either."""
    r = json.loads(line.decode("utf-8"), object_pairs_hook=unique_keys)
    kind = next((k for k in r if k in SHAPES), None)
    if kind is None:
        refuse(f"a record of no known kind holds the keys {sorted(r)}")
    keys, form = SHAPES[kind]
    if r.keys() != keys:
        refuse(f"{kind} record: holds the keys {sorted(r)}, not {sorted(keys)}")
    check(kind, form, r[kind])
    return r


def records(path):
    return (load(line) for line in record_lines(path))


def name_table(path, encoded=False):
    """Every name of the stream, by index: dotted for display (`a.b.0`), or with encoded=True in the
    injective encoding theorems.lean's `enc` uses (each component as `s<utf-8 length>:<bytes>` or
    `n<digits>:`), which is what every comparison uses: dotted names of different structure can agree."""
    names = {0: ""}
    for r in records(path):
        if "in" in r:
            # one name per index, its prefix defined before it
            define(names, "name", r["in"])
            pre = (r.get("str") or r.get("num") or {}).get("pre")
            if type(pre) is not int or pre not in names:
                refuse(f"name index {r['in']} names an undefined prefix {pre!r}")
        if "str" in r and "in" in r:
            pre, s = r["str"]["pre"], r["str"]["str"]
            if any(ord(c) < 32 or ord(c) == 127 for c in s):
                # every output is line-based: such a name could split one line into two (an axiom
                # list gaining an allowlisted line); fail closed, as theorems.lean does
                refuse(f"a name component holds a control character: {s!r}")
            if encoded: names[r["in"]] = names[pre] + "s" + lstr(s)
            else: names[r["in"]] = s if names[pre] == "" else names[pre] + "." + s
        elif "num" in r and "in" in r:
            pre, i = r["num"]["pre"], r["num"]["i"]
            if encoded: names[r["in"]] = names[pre] + f"n{i}:"
            else: names[r["in"]] = str(i) if names[pre] == "" else f"{names[pre]}.{i}"
    return names


def lstr(s):
    return f"{len(s.encode('utf-8'))}:{s}"


def decls(path, emit):
    """Every declaration of the stream in the canonical declaration form theorems.lean renders from
    Lean's own environment (PROOF_MODE=decls; change both or neither): declarations in name order,
    each field's expression before the next field and an expression's children left to right; each
    distinct node numbered when first met and written as `<number>\t<node>` naming its children by
    number; then the line `D\t<name>\t<kind>\t<fields>`. Binder names, binder annotations, the let
    `nondep` flag and metadata are erased: the kernel ignores them, and lean4export shares one index
    among expressions equal under Lean's `Expr` BEq, which ignores exactly those."""
    names, lvrec, exrec, consts = name_table(path, encoded=True), {0: None}, {}, {}
    for line in record_lines(path):
        r = load(line)
        if "in" in r:
            continue                    # names: name_table above
        elif "il" in r:
            lvrec[define(lvrec, "level", r["il"])] = r
        elif "ie" in r:
            define(exrec, "expression", r["ie"])
            # Keep serialized records until the DAG traversal needs them. Retaining millions of
            # nested Python dictionaries at once dominates the compiler export's memory use.
            exrec[r["ie"]] = line
        elif "inductive" in r:
            ind = r["inductive"]
            for t in ind["types"]: consts.setdefault(names[t["name"]], []).append(("inductive", t))
            for c in ind["ctors"]: consts.setdefault(names[c["name"]], []).append(("ctor", c))
            for c in ind["recs"]: consts.setdefault(names[c["name"]], []).append(("rec", c))
        else:
            for k in ("axiom", "def", "thm", "opaque", "quot"):
                if k in r:
                    consts.setdefault(names[r[k]["name"]], []).append((k, r[k]))
    lv = {0: "0"}

    def level(i):
        if i in lv:
            return lv[i]
        r = lvrec[i]
        if "succ" in r: out = f"(s {level(r['succ'])})"
        elif "max" in r: out = f"(max {level(r['max'][0])} {level(r['max'][1])})"
        elif "imax" in r: out = f"(imax {level(r['imax'][0])} {level(r['imax'][1])})"
        elif "param" in r: out = f"(p {names[r['param']]})"
        lv[i] = out
        return out

    def children(r):
        if "app" in r: return [r["app"]["fn"], r["app"]["arg"]]
        for k in ("lam", "forallE"):
            if k in r: return [r[k]["type"], r[k]["body"]]
        if "letE" in r: return [r["letE"]["type"], r["letE"]["value"], r["letE"]["body"]]
        if "mdata" in r: return [r["mdata"]["expr"]]
        if "proj" in r: return [r["proj"]["struct"]]
        return []

    ids, num = {}, {}

    def node(text):
        if text not in ids:
            ids[text] = len(ids)
            emit(f"{ids[text]}\t{text}")
        return ids[text]

    def dag(root):
        # iterative post-order, children left to right: terms nest far deeper than Python's recursion
        stack = [(root, None)]
        while stack:
            i, r = stack.pop()
            if i in num:
                continue
            if r is None:
                # already parsed, and its keys checked, by the first pass
                r = json.loads(exrec.pop(i))
                stack.append((i, r))
                stack.extend((c, None) for c in reversed(children(r)))
                continue
            c = [num[j] for j in children(r)]
            if "bvar" in r: num[i] = node(f"(b {r['bvar']})")
            elif "sort" in r: num[i] = node(f"(S {level(r['sort'])})")
            elif "const" in r:
                k = r["const"]
                num[i] = node(f"(c {names[k['name']]} [{' '.join(level(u) for u in k['us'])}])")
            elif "app" in r: num[i] = node(f"(a {c[0]} {c[1]})")
            elif "lam" in r: num[i] = node(f"(l {c[0]} {c[1]})")
            elif "forallE" in r: num[i] = node(f"(f {c[0]} {c[1]})")
            elif "letE" in r: num[i] = node(f"(let {c[0]} {c[1]} {c[2]})")
            elif "natVal" in r: num[i] = node(f"(n {r['natVal']})")
            elif "strVal" in r: num[i] = node(f"(str {lstr(r['strVal'])})")
            elif "mdata" in r: num[i] = c[0]
            elif "proj" in r:
                k = r["proj"]
                num[i] = node(f"(j {names[k['typeName']]} {k['idx']} {c[0]})")
        return num[root]

    def nms(xs):
        return "".join(names[x] + ";" for x in xs)      # `;`-terminated: [] and [anonymous] differ

    def flag(b):
        return "1" if b else "0"

    for n in sorted(consts):
        if len(consts[n]) != 1:
            refuse(f"the stream declares {n} {len(consts[n])} times")
        kind, d = consts[n][0]
        lp = nms(d["levelParams"])
        t = dag(d["type"])
        # the kind goes in by concatenation: an encoded name may contain braces
        def head(k): return "D\t" + n + "\t" + k + f"\t[{lp}]\tT={t}"
        if kind == "axiom":
            line = head("axiom") + f" unsafe={flag(d['isUnsafe'])}"
        elif kind == "def":
            v = dag(d["value"])
            h = d["hints"]
            hints = h if isinstance(h, str) else f"regular {h['regular']}"
            line = head("def") + f" V={v} hints={hints} safety={d['safety']} all=[{nms(d['all'])}]"
        elif kind == "thm":
            line = head("thm") + f" V={dag(d['value'])} all=[{nms(d['all'])}]"
        elif kind == "opaque":
            v = dag(d["value"])
            line = head("opaque") + f" V={v} unsafe={flag(d['isUnsafe'])} all=[{nms(d['all'])}]"
        elif kind == "quot":
            line = head("quot") + f" kind={d['kind']}"
        elif kind == "inductive":
            line = head("inductive") + (
                f" params={d['numParams']} indices={d['numIndices']} all=[{nms(d['all'])}]"
                f" ctors=[{nms(d['ctors'])}] rec={flag(d['isRec'])} unsafe={flag(d['isUnsafe'])}"
                f" reflexive={flag(d['isReflexive'])} nested={d['numNested']}")
        elif kind == "ctor":
            line = head("ctor") + (
                f" induct={names[d['induct']]} cidx={d['cidx']} params={d['numParams']}"
                f" fields={d['numFields']} unsafe={flag(d['isUnsafe'])}")
        else:
            rules = "; ".join(f"{names[x['ctor']]} {x['nfields']} {dag(x['rhs'])}" for x in d["rules"])
            line = head("rec") + (
                f" all=[{nms(d['all'])}] params={d['numParams']} indices={d['numIndices']}"
                f" motives={d['numMotives']} minors={d['numMinors']} k={flag(d['k'])}"
                f" unsafe={flag(d['isUnsafe'])} rules=[{rules}]")
        emit(line)


def decl_names_all(path):
    names = name_table(path, encoded=True)
    out = []
    for r in records(path):
        if "inductive" in r:
            for k in ("types", "ctors", "recs"):
                out.extend(names[x["name"]] for x in r["inductive"][k])
        else:
            out.extend(names[r[k]["name"]] for k in ("axiom", "def", "thm", "opaque", "quot") if k in r)
    return sorted(out)


def decl_names(path, kind, encoded=False):
    names = name_table(path, encoded)
    return sorted(names[r[kind]["name"]] for r in records(path) if kind in r)


def main(argv):
    if len(argv) < 3:
        print(__doc__, file=sys.stderr)
        return 2
    cmd, path = argv[1], argv[2]
    if cmd == "meta":
        first = next(records(path))
        if list(first) != ["meta"]:
            refuse(f"the first record is not the metadata alone: {list(first)}")
        m = first["meta"]
        versions = [m["lean"]["version"], m["exporter"]["version"], m["format"]["version"]]
        # printed space-separated on one line: each must be one printable word
        if not all(isinstance(v, str) and v and v.isascii() and v.isprintable() and " " not in v
                   for v in versions):
            refuse(f"a metadata version is not one printable word: {versions!r}")
        print(*versions)
    elif cmd == "theorems":
        print("\n".join(decl_names(path, "thm", encoded=True)))
    elif cmd == "decls":
        decls(path, print)
    elif cmd == "encode":
        print("\n".join(v for k, v in sorted(name_table(path, encoded=True).items()) if k))
    elif cmd == "names":
        print("\n".join(decl_names_all(path)))
    elif cmd == "count":
        kinds = ("axiom", "def", "thm", "opaque", "quot", "inductive")
        print(sum(1 for r in records(path) if any(k in r for k in kinds)), len(decl_names_all(path)))
    elif cmd == "axioms":
        for name in decl_names(path, "axiom", encoded=True):
            print(name)
    elif cmd == "swap" and len(argv) == 6:
        a, b, out = argv[3], argv[4], argv[5]
        names, shown = name_table(path, encoded=True), name_table(path)
        value, line, show = {}, {}, {}
        for i, r in enumerate(records(path)):
            if "thm" in r:
                n = names[r["thm"]["name"]]
                value[n], line[n], show[n] = r["thm"]["value"], i, shown[r["thm"]["name"]]
        if a not in value or b not in value:
            print(f"swap: theorem not exported: {a if a not in value else b}", file=sys.stderr)
            return 2
        # The stream defines every expression before its first use. The LATER theorem receives the
        # earlier one's proof, so the doctored stream stays well-formed and the only defect left is
        # the one under test: a proof of the wrong statement. (The other way round, the checker
        # refuses a forward reference and never reaches the type.)
        receiver, donor = (a, b) if line[a] > line[b] else (b, a)
        with open(out, "w", encoding="utf-8") as o:
            for r in records(path):
                if "thm" in r and names[r["thm"]["name"]] == receiver:
                    r["thm"]["value"] = value[donor]
                o.write(json.dumps(r, separators=(",", ":")) + "\n")
        print(show[receiver], show[donor], receiver, donor)
    else:
        print(__doc__, file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
