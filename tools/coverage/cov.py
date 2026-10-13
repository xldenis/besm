#!/usr/bin/env python3
"""Instruction-level coverage of the PP-BESM compiler (compile-pp images) over harness specs.

Only the compile phase is measured: the VM boots the compiler (MP-1 .. IV-PP-3) on the spec's tape.
The compiled programme's own run is not traced.

How it works
  * The VM (besm-vm, built with the coverage counters) runs with --coverage=<file> and writes,
    per executed (16-bit debug metadata, address): executions, branch taken / not-taken counts and the
    last branch target.  The debug metadata (bits 48..63 of every assembled instruction word:
    pass(2) proc-index(4) operator(10)) survives self-modification (the VM only rewrites bits 0..38) and
    is loaded together with each PP overlay, so it identifies which overlay a cell belongs to.
  * The static universe comes from a layout dump of the assembler (hs/Dump.hs, run with
    `stack runghc -- -iapp Dump.hs` in a compile-pp checkout): every block in layout order with its
    cell kinds, every local constant (data, not counted), and every block in emission (source) order,
    which attributes anonymous blocks (temp numbers 998, 997, ... allocated after a terminator inside
    an operator) to the book operator that emitted them.  The dump is cross-checked against the disk
    images word by word.  Without a dump the universe is derived from the images and source maps alone
    (anonymous blocks then go to the nearest preceding named operator in layout order).

Usage
  cov.py [--images DIR] [--layout FILE | --cpp DIR] [--specs PATH ...] [--out DIR] [--jobs N] [--reuse]
"""

import argparse
import collections
import concurrent.futures as cf
import datetime
import glob
import json
import os
import re
import subprocess
import sys
import tomllib

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
DEFAULT_IMAGES = os.path.join(REPO, "besm-vm")
DEFAULT_TRACER = os.path.join(REPO, "besm-vm", "target", "release", "besm-vm")
DEFAULT_SPECS = os.path.join(REPO, "harness", "tests")

# Canonical procedure order of each pass module (= proc index in the debug metadata), from app/Compiler.hs.
PROCS = {
    1: ["MP-1", "PP-1-1", "PP-1-2", "PP-1-3"],
    2: ["MP-2", "I-PP-2", "II-PP-2", "III-PP-2"],
    3: ["MP-3", "I-PP-3", "II-PP-3", "III-PP-3", "IV-PP-3"],
}
BOOK_NAME = {"PP-1-1": "I-PP-1 (logical)", "PP-1-2": "II-PP-1 (arithmetic)", "PP-1-3": "III-PP-1 (economy)",
             "I-PP-2": "I-PP-2 (loops)", "II-PP-2": "II-PP-2 (control)", "III-PP-2": "III-PP-2 (distribution)"}
# Where each procedure's source lives: (file relative to src/Besm, top-level definition).
SOURCES = {
    "MP-1": ("PP1.hs", "mp1"), "PP-1-1": ("PP1/Logical.hs", "pp1_1"),
    "PP-1-2": ("PP1/Arithmetic.hs", "arithCoder"), "PP-1-3": ("PP1/Economy.hs", "pp1_3"),
    "MP-2": ("PP2.hs", "mp2"), "I-PP-2": ("PP2/Loop.hs", "pp2_1"), "II-PP-2": ("PP2/Control.hs", "pp2_2"),
    "III-PP-2": ("PP2/Distribute.hs", "pp2_3"),
    "MP-3": ("PP3.hs", "mp3"), "I-PP-3": ("PP3.hs", "pp3_1"), "II-PP-3": ("PP3.hs", "pp3_2"),
    "III-PP-3": ("PP3.hs", "pp3_3"), "IV-PP-3": ("PP3.hs", "pp3_4"),
}
COND_KINDS = {"Comp", "CompWord", "CompMod"}
SLOT_KINDS = {"Empty"}

OPC = {0x01: "Add", 0x02: "Sub", 0x03: "Mult", 0x04: "Div", 0x05: "AddE", 0x06: "SubE", 0x07: "Ce", 0x08: "Xa",
       0x09: "Xb", 0x0A: "DivA", 0x0B: "DivB", 0x0C: "TN", 0x0D: "TMin", 0x0E: "TMod", 0x0F: "TSign", 0x10: "TExp",
       0x11: "Shift", 0x12: "AI", 0x13: "I", 0x14: "Comp", 0x15: "CompMod", 0x16: "Ma", 0x17: "Mb", 0x19: "JCC",
       0x1A: "CLCC", 0x1B: "CCCC", 0x1C: "SwitchStop", 0x1D: "LogMult", 0x1F: "Stop"}


def opcode_kind(word):
    op = (word >> 33) & 0x3F
    if op == 0x34:
        return "CompWord"
    if op == 0x31:
        return "ShiftAll"
    if op == 0x32:
        return "AICarry"
    return OPC.get(op & 0x1F, "?%02x" % op)


def fields(word):
    return (word >> 22) & 0x7FF, (word >> 11) & 0x7FF, word & 0x7FF


def meta_of(word):
    m = (word >> 48) & 0xFFFF
    return m >> 14, (m >> 10) & 0xF, m & 0x3FF


# ---------------------------------------------------------------------------------------------------------
# Static model


class Cell:
    __slots__ = ("pass_", "ix", "addr", "kind", "blk_op", "op", "idx", "word")

    def __init__(self, pass_, ix, addr, kind, blk_op, op, idx, word):
        self.pass_, self.ix, self.addr, self.kind, self.blk_op, self.op, self.idx, self.word = \
            pass_, ix, addr, kind, blk_op, op, idx, word

    @property
    def key(self):
        return (self.pass_, self.ix, self.addr)


def read_image(path):
    with open(path) as f:
        return [int(l.strip() or "0", 16) for l in f][:1023]


def parse_sm(path):
    procs = {}
    with open(path) as f:
        for line in f:
            m = re.match(r"(\d+) proc (start|end)\. (\S+)", line)
            if m:
                procs.setdefault(m.group(3), {})[m.group(2)] = int(m.group(1))
    return procs


def beta_cr(images):
    """β_cr, the cell below PP-2's resident region (`data start` in the PP-2 source map)."""
    with open(os.path.join(images, "pp2.sm")) as f:
        for line in f:
            if line.split()[1:] == ["data", "start."]:
                return int(line.split()[0]) - 1
    sys.exit("no `data start` in pp2.sm")


def parse_layout(path):
    """Parse the Dump.hs output -> {pass: [proc dict]}."""
    mods = {}
    cur = None
    with open(path) as f:
        for line in f:
            t = line.rstrip("\n").split(" ", 5)
            if t[0] == "M":
                cur = mods.setdefault(int(t[1]), [])
            elif t[0] == "P":
                cur.append({"ix": int(t[1]), "name": t[2], "start": int(t[3]), "len": int(t[4]),
                            "consts": [], "blocks": [], "emit": []})
            elif t[0] == "K":
                cur[-1]["consts"].append((int(t[1]), int(t[2])))
            elif t[0] == "B":
                kinds = t[5].split(",") if len(t) > 5 and t[5] else []
                cur[-1]["blocks"].append({"addr": int(t[1]), "op": int(t[2]), "len": int(t[3]), "term": t[4],
                                          "kinds": kinds})
            elif t[0] == "E":
                cur[-1]["emit"].append((int(t[1]), int(t[2])))
    return mods


def owners_from_emission(emit):
    """Block j of a procedure in emission order is anonymous iff its number is 999 - j (runBuilder starts at
    op 999, every terminator allocates the next temp 998, 997, ...).  Anonymous blocks belong to the most
    recent named operator.  Returns {block op: (owner op, emission rank)}."""
    owner = {}
    cur = None
    for j, (opn, ln) in enumerate(emit):
        if opn == 999 - j:
            owner[opn] = (cur if cur is not None else opn, j)
        else:
            cur = opn
            owner[opn] = (opn, j)
    return owner


class Model:
    def __init__(self, images, layout=None):
        self.images = images
        self.cells = {}          # (pass, ix, addr) -> Cell
        self.procs = {}          # (pass, ix) -> dict(name, start, end)
        self.ops = collections.OrderedDict()  # (pass, ix, op) -> [cells in index order]
        self.warnings = []
        self.disk = {p: read_image(os.path.join(images, "mp%d.txt" % p)) for p in (1, 2, 3)}
        self.mode = "layout" if layout else "images"
        if layout:
            self._from_layout(parse_layout(layout))
        else:
            self._from_images()
        for c in sorted(self.cells.values(), key=lambda c: (c.pass_, c.ix, c.op, c.idx)):
            self.ops.setdefault((c.pass_, c.ix, c.op), []).append(c)

    def disk_word(self, pass_, ix, addr):
        pr = self.procs[(pass_, ix)]
        return self.disk[pass_][pr["disk"] + addr - pr["start"]]

    def _set_disk_offsets(self, pass_, lens):
        """Procedures sit at the end of the disk image, in procedure-index order."""
        off = 1023 - sum(lens)
        for ix, ln in enumerate(lens):
            self.procs[(pass_, ix)]["disk"] = off
            off += ln

    def _from_layout(self, mods):
        mismatch = 0
        for pass_, plist in mods.items():
            for pr in plist:
                self.procs[(pass_, pr["ix"])] = {"name": pr["name"], "start": pr["start"],
                                                 "end": pr["start"] + pr["len"] - 1}
            self._set_disk_offsets(pass_, [pr["len"] for pr in plist])
            for pr in plist:
                ix = pr["ix"]
                own = owners_from_emission(pr["emit"])
                # cells per block op, in emission order of blocks; layout-inserted jumps follow their predecessor
                per_op_blocks = collections.defaultdict(list)
                prev_owner = None
                # Block addresses are recomputed from the cumulative lengths: the dump's base address of a
                # layout-inserted jump block is one too high (Assembler.addJump offsets it by blockLen + 1).
                pos = pr["start"] + sum(sz for _, sz in pr["consts"])
                for b in pr["blocks"]:
                    if b["addr"] != pos and b["op"] in own:
                        self.warnings.append("%s op %d: dump address %d, cumulative %d" % (pr["name"], b["op"], b["addr"], pos))
                    b["addr"] = pos
                    pos += b["len"]
                    if len(b["kinds"]) != b["len"]:
                        self.warnings.append("block %s/%d op %d: %d kinds for len %d" % (
                            pr["name"], b["addr"], b["op"], len(b["kinds"]), b["len"]))
                    if b["op"] in own:
                        o, rank = own[b["op"]]
                        prev_owner = (o, rank)
                        b["owner"], b["rank"] = o, (rank, 0)
                    else:  # jump block inserted by the layout (operator number 0)
                        o, rank = prev_owner if prev_owner else (b["op"], -1)
                        b["owner"], b["rank"] = o, (rank, 1)
                    per_op_blocks[b["owner"]].append(b)
                for o, bl in per_op_blocks.items():
                    idx = 0
                    for b in sorted(bl, key=lambda b: b["rank"]):
                        for k in range(b["len"]):
                            a = b["addr"] + k
                            w = self.disk_word(pass_, ix, a)
                            mp, mi, mo = meta_of(w)
                            if (mp, mi, mo) != (pass_, ix, b["op"]):
                                mismatch += 1
                            kind = b["kinds"][k] if k < len(b["kinds"]) else "?"
                            self.cells[(pass_, ix, a)] = Cell(pass_, ix, a, kind, b["op"], o, idx, w)
                            idx += 1
                for (a, sz) in pr["consts"]:
                    for k in range(sz):
                        w = self.disk_word(pass_, ix, a + k)
                        if (w >> 48) != 0:
                            mismatch += 1
        if mismatch:
            self.warnings.append("layout/image mismatch on %d cells: the layout dump does not match the images" % mismatch)
        self.layout_mismatch = mismatch

    def _from_images(self):
        self.layout_mismatch = None
        for pass_ in (1, 2, 3):
            sm = parse_sm(os.path.join(self.images, "pp%d.sm" % pass_))
            lens = []
            for ix, nm in enumerate(PROCS[pass_]):
                s, e = sm[nm]["start"], sm[nm]["end"]
                self.procs[(pass_, ix)] = {"name": nm, "start": s, "end": e}
                lens.append(e - s + 1)
            self._set_disk_offsets(pass_, lens)
            for ix, nm in enumerate(PROCS[pass_]):
                pr = self.procs[(pass_, ix)]
                cur, idx = None, collections.Counter()
                for a in range(pr["start"], pr["end"] + 1):
                    w = self.disk_word(pass_, ix, a)
                    mp, mi, mo = meta_of(w)
                    if mp == 0 and mi == 0 and mo == 0:
                        continue  # data
                    if (mp, mi) != (pass_, ix):
                        self.warnings.append("%s: cell %d carries metadata of pass %d proc %d" % (nm, a, mp, mi))
                    if 0 < mo < 500:
                        cur = mo
                    o = mo if (cur is None or 0 < mo < 500) else cur
                    kind = opcode_kind(w) if (w & ((1 << 39) - 1)) else "Empty"
                    self.cells[(pass_, ix, a)] = Cell(pass_, ix, a, kind, mo, o, idx[o], w)
                    idx[o] += 1

    def name(self, pass_, ix):
        return self.procs[(pass_, ix)]["name"]

    def label(self, cell):
        return "%s op %d #%d" % (self.name(cell.pass_, cell.ix), cell.op, cell.idx)

    def resolve(self, pass_, src_ix, addr):
        """Cells that a jump to addr from procedure src_ix of this pass may land on.  In passes 2 and 3 the
        PP blocks (proc index > 0) are overlays: an overlay can only reach itself or the resident MP."""
        cands = [(pass_, j, addr) for (p, j), pr in self.procs.items()
                 if p == pass_ and pr["start"] <= addr <= pr["end"] and (pass_, j, addr) in self.cells]
        same = [k for k in cands if k[1] == src_ix]
        if same:
            return same
        if pass_ > 1 and src_ix > 0:
            return [k for k in cands if k[1] == 0]
        return cands

    def successors(self, cell):
        w = cell.word
        _, b, c = fields(w)
        if cell.kind == "RetCell":
            return []  # filled with the return jump at run time
        k = opcode_kind(w) if (w & ((1 << 39) - 1)) else "Empty"
        nxt = [cell.addr + 1]
        if k in COND_KINDS:
            tg = [c, cell.addr + 1]
        elif k == "CCCC":
            tg = [c] + (nxt if b else [])
        elif k == "CLCC":
            tg = [c, cell.addr + 1]
        elif k in ("Stop", "SwitchStop", "JCC"):
            tg = []  # JCC resumes at the global counter (the cell after the CLCC, an edge of the CLCC)
        else:
            tg = nxt
        out = []
        for t in tg:
            out.extend(self.resolve(cell.pass_, cell.ix, t))
        return out


# ---------------------------------------------------------------------------------------------------------
# Book descriptions


def op_descriptions(cpp_src):
    """{proc name: {op: first sentence of the 'Op. N ...' comment}}"""
    out = {}
    if not cpp_src or not os.path.isdir(cpp_src):
        return out
    files = collections.defaultdict(list)
    for nm, (f, d) in SOURCES.items():
        files[f].append((nm, d))
    for f, defs in files.items():
        path = os.path.join(cpp_src, f)
        if not os.path.exists(path):
            continue
        lines = open(path, encoding="utf-8").read().split("\n")
        starts = []
        for nm, d in defs:
            for i, l in enumerate(lines):
                if re.match(r"^%s\s*(::|=)" % re.escape(d), l):
                    starts.append((i, nm))
                    break
        starts.sort()
        for k, (i, nm) in enumerate(starts):
            j = starts[k + 1][0] if k + 1 < len(starts) else len(lines)
            # include the comment block just above the definition start of the first op
            d = out.setdefault(nm, {})
            for n in range(i, j):
                m = re.match(r"^\s*Ops?\.\s*((?:\d+\s*(?:,|and|&|-|–|to)?\s*)+)(.*)", lines[n])
                if not m:
                    continue
                nums = [int(x) for x in re.findall(r"\d+", m.group(1))]
                text = [lines[n].strip()]
                for l2 in lines[n + 1:n + 6]:
                    s2 = l2.strip()
                    if not s2 or s2.startswith("-}") or s2.startswith("Note") or s2.startswith("┌"):
                        break
                    text.append(s2)
                head = lines[n].strip()
                cut = len(head) - len(m.group(2).strip()) if m.group(2).strip() else len(head)
                body = " ".join([head[cut:]] + text[1:]).strip()
                # first sentence of the description (after the "Op. N" prefix)
                body = re.split(r"(?<=[.;])\s+(?=[A-Z(])", body, maxsplit=1)[0]
                desc = (head[:cut] + body).strip()
                for x in nums:
                    d.setdefault(x, desc[:220])
            # operators without an "Op. N" paragraph: use the comment just above `operator N`
            prev = i
            for n in range(i, j):
                m = re.match(r"^\s*operator\s+(\d+)\b", lines[n])
                if not m:
                    continue
                x = int(m.group(1))
                if x not in d:
                    txt = ""
                    k = n - 1
                    while k > prev and not txt:
                        l = lines[k].strip()
                        if l.startswith("--"):
                            txt = l.lstrip("- ").strip()
                        elif l.startswith("-}"):
                            k2 = k - 1
                            while k2 > prev and "{-" not in lines[k2]:
                                k2 -= 1
                            block = [t.strip() for t in lines[k2:k] if t.strip() and t.strip() != "{-"]
                            txt = block[0].lstrip("{- ").strip() if block else ""
                            if txt:
                                txt = "[comment above, not this op's paragraph] " + txt
                        elif l and not l.startswith("{-"):
                            break
                        k -= 1
                    if txt:
                        d[x] = txt[:220]
                prev = n
    return out


# ---------------------------------------------------------------------------------------------------------
# Running specs


def load_specs(paths, include_skipped):
    specs = []
    for p in paths:
        files = sorted(glob.glob(os.path.join(p, "**", "*.toml"), recursive=True)) if os.path.isdir(p) else [p]
        base_root = p if os.path.isdir(p) else os.path.dirname(p)
        for f in files:
            if f.endswith(".pp"):
                specs.append({"name": os.path.splitext(os.path.basename(f))[0], "pp": f, "inline": None})
                continue
            with open(f, "rb") as fh:
                data = tomllib.load(fh)
            if data.get("skip") and not include_skipped:
                continue
            name = os.path.splitext(os.path.relpath(f, base_root))[0]
            if "source" in data:
                specs.append({"name": name, "pp": os.path.normpath(os.path.join(os.path.dirname(f), data["source"])),
                              "inline": None, "xfail": data.get("xfail"), "control_panel": data.get("control_panel")})
            elif "program" in data:
                specs.append({"name": name, "pp": None, "inline": data["program"], "xfail": data.get("xfail"),
                              "control_panel": data.get("control_panel")})
    return specs


def run_spec(spec, args, rundir):
    safe = spec["name"].replace("/", "__")
    covf = os.path.join(rundir, safe + ".cov")
    if args.reuse and os.path.exists(covf):
        return spec["name"], covf, None
    pp = spec["pp"]
    if pp is None:
        pp = os.path.join(rundir, safe + ".pp")
        with open(pp, "w") as f:
            f.write(spec["inline"])
    tape = os.path.join(rundir, safe + ".tape.txt")
    r = subprocess.run([args.pp_besm, "print", "--beta-cr", "%X" % args.beta_cr, pp], capture_output=True, text=True)
    if r.returncode != 0:
        return spec["name"], None, "encode failed: " + r.stderr.strip().splitlines()[-1] if r.stderr.strip() else "encode failed"
    with open(tape, "w") as f:
        f.write(r.stdout)
    img = lambda n: os.path.join(args.images, n)
    cmd = [args.tracer, "--bootloader=" + img("boot.txt"), "--md0=" + img("mp1.txt"), "--md4=" + img("mp2.txt"),
           "--md3=" + img("mp3.txt"), "--md2=" + tape, "--start-address=1025", "trace", "--no-trace",
           "--max-steps=%d" % args.max_steps, "--coverage=" + covf]
    if spec.get("control_panel") is not None:  # DS 1100, IV-PP-3's options (needs tracer with --control-panel)
        cmd.append("--control-panel=" + spec["control_panel"])
    try:
        subprocess.run(cmd, capture_output=True, text=True, timeout=args.timeout)
    except subprocess.TimeoutExpired:
        return spec["name"], None, "timeout"
    if not os.path.exists(covf):
        return spec["name"], None, "no coverage written"
    return spec["name"], covf, None


def read_cov(path):
    status, steps, ex = "?", 0, {}
    with open(path) as f:
        for line in f:
            t = line.split()
            if t[0] == "S":
                steps, status = int(t[1]), " ".join(t[2:])
            elif t[0] == "C":
                meta, addr, n, tk, nt, tgt = map(int, t[1:7])
                ex[(meta >> 14, (meta >> 10) & 0xF, addr)] = (n, tk, nt, tgt, meta & 0x3FF)
    return status, steps, ex


# ---------------------------------------------------------------------------------------------------------
# Aggregation


def aggregate(model, runs):
    """runs: {spec: (status, steps, ex)} -> result dict"""
    cells = model.cells
    exec_by = collections.defaultdict(dict)   # key -> {spec: count}
    taken_by = collections.defaultdict(set)   # key -> specs that took the branch
    fall_by = collections.defaultdict(set)    # key -> specs that fell through
    other = collections.Counter()             # executed cells outside the universe
    meta_mismatch = collections.Counter()
    for spec, (status, steps, ex) in runs.items():
        for key, (n, tk, nt, tgt, mop) in ex.items():
            if key not in cells:
                p, ix, a = key
                other[("DS" if a > 1023 else ("pass%d/proc%d" % (p, ix) if p else "no-metadata"), a)] += n
                continue
            if cells[key].blk_op != mop:
                meta_mismatch[key] += 1
            exec_by[key][spec] = n
            if tk:
                taken_by[key].add(spec)
            if nt:
                fall_by[key].add(spec)
    return exec_by, taken_by, fall_by, other, meta_mismatch


def build_report(model, runs, descs, args, failed):
    exec_by, taken_by, fall_by, other, meta_mismatch = aggregate(model, runs)
    cells = model.cells
    specs = sorted(runs)
    res = {"images": os.path.abspath(args.images), "mode": model.mode, "specs": len(specs),
           "layout_mismatch": model.layout_mismatch, "warnings": model.warnings, "procs": [], "failed": failed}

    def desc(pass_, ix, op):
        return descs.get(model.name(pass_, ix), {}).get(op, "")

    # per procedure summary
    by_proc = collections.OrderedDict()
    for (p, ix) in sorted(model.procs):
        by_proc[(p, ix)] = [c for c in cells.values() if c.pass_ == p and c.ix == ix]
    tot = collections.Counter()
    never_ops, partial_ops, one_sided, never_br = [], [], [], []
    for (p, ix), cl in by_proc.items():
        nm = model.name(p, ix)
        instrs = [c for c in cl if c.kind not in SLOT_KINDS]
        slots = [c for c in cl if c.kind in SLOT_KINDS]
        conds = [c for c in cl if c.kind in COND_KINDS]
        dyn = [c for c in cl if c.kind not in COND_KINDS and (taken_by.get(c.key) or fall_by.get(c.key))]
        ops = sorted({c.op for c in cl})
        ops_hit = sorted({c.op for c in cl if c.key in exec_by})
        both = [c for c in conds if taken_by.get(c.key) and fall_by.get(c.key)]
        one = [c for c in conds if c.key in exec_by and not (taken_by.get(c.key) and fall_by.get(c.key))]
        nev = [c for c in conds if c.key not in exec_by]
        row = {"pass": p, "proc": nm, "book": BOOK_NAME.get(nm, nm), "ops_total": len(ops), "ops_hit": len(ops_hit),
               "instr_total": len(instrs), "instr_hit": sum(1 for c in instrs if c.key in exec_by),
               "slots_total": len(slots), "slots_hit": sum(1 for c in slots if c.key in exec_by),
               "br_total": len(conds), "br_both": len(both), "br_one": len(one), "br_never": len(nev),
               "dyn_branches": len(dyn)}
        res["procs"].append(row)
        for k in ("ops_total", "ops_hit", "instr_total", "instr_hit", "slots_total", "slots_hit", "br_total",
                  "br_both", "br_one", "br_never"):
            tot[k] += row[k]
        opcells = collections.defaultdict(list)
        for c in cl:
            opcells[c.op].append(c)
        for op in ops:
            oc = sorted(opcells[op], key=lambda c: c.idx)
            hit = [c for c in oc if c.key in exec_by]
            if not hit:
                never_ops.append({"pass": p, "proc": nm, "op": op, "cells": len(oc),
                                  "addrs": "%d-%d" % (min(c.addr for c in oc), max(c.addr for c in oc)),
                                  "desc": desc(p, ix, op), "frontier": frontier(model, oc, exec_by, taken_by, fall_by)})
            elif len(hit) < len(oc):
                miss = [c for c in oc if c.key not in exec_by]
                partial_ops.append({"pass": p, "proc": nm, "op": op, "cells": len(oc), "missed": len(miss),
                                    "missed_idx": [c.idx for c in miss], "missed_addr": [c.addr for c in miss],
                                    "missed_kinds": [c.kind for c in miss], "desc": desc(p, ix, op)})
        for c in one:
            t = bool(taken_by.get(c.key))
            _, _, tgt = fields(c.word)
            # missing direction: the jump target if never taken, the next cell if never fallen through
            miss_addr = tgt if not t else c.addr + 1
            miss_cells = model.resolve(p, ix, miss_addr)
            miss_lbl = ", ".join(model.label(cells[k]) for k in miss_cells) or "addr %d" % miss_addr
            miss_hit = any(k in exec_by for k in miss_cells)
            one_sided.append({"pass": p, "proc": nm, "op": c.op, "idx": c.idx, "addr": c.addr, "kind": c.kind,
                              "seen": "taken" if t else "fallthrough", "missing": "fallthrough" if t else "taken",
                              "missing_target": miss_lbl, "missing_target_reached_otherwise": miss_hit,
                              "specs": len(exec_by[c.key]), "exec": sum(exec_by[c.key].values()),
                              "desc": desc(p, ix, c.op)})
        for c in nev:
            never_br.append({"pass": p, "proc": nm, "op": c.op, "idx": c.idx, "addr": c.addr})
    res["totals"] = dict(tot)
    res["never_ops"] = never_ops
    res["partial_ops"] = partial_ops
    res["one_sided"] = one_sided
    res["never_branches"] = never_br
    res["other_executed"] = [{"where": w, "addr": a, "count": n} for (w, a), n in sorted(other.items())]
    res["meta_mismatch"] = len(meta_mismatch)

    # per spec contribution
    cover = {s: set() for s in specs}
    for key, d in exec_by.items():
        for s in d:
            cover[s].add(("x",) + key)
    for key, ss in taken_by.items():
        if cells[key].kind in COND_KINDS:
            for s in ss:
                cover[s].add(("T",) + key)
    for key, ss in fall_by.items():
        if cells[key].kind in COND_KINDS:
            for s in ss:
                cover[s].add(("F",) + key)
    owners = collections.defaultdict(set)
    for s, items in cover.items():
        for it in items:
            owners[it].add(s)
    rows = []
    for s in specs:
        st, steps, _ = runs[s]
        uniq = [it for it in cover[s] if len(owners[it]) == 1]
        uops = {(it[1], it[2], cells[it[1:]].op) for it in uniq if it[0] == "x"}
        # ops touched by nobody else
        rows.append({"spec": s, "status": st, "steps": steps,
                     "instr": sum(1 for it in cover[s] if it[0] == "x"),
                     "outcomes": sum(1 for it in cover[s] if it[0] != "x"),
                     "uniq_instr": sum(1 for it in uniq if it[0] == "x"),
                     "uniq_outcomes": sum(1 for it in uniq if it[0] != "x"),
                     "uniq_where": sorted({"%s op %d" % (model.name(p, ix), op) for (p, ix, op) in uops})})
    # greedy set cover
    remaining = set(owners)
    order = []
    left = set(specs)
    while remaining and left:
        best = max(sorted(left), key=lambda s: len(cover[s] & remaining))
        gain = len(cover[best] & remaining)
        if gain == 0:
            break
        order.append({"spec": best, "gain": gain})
        remaining -= cover[best]
        left.discard(best)
    res["per_spec"] = rows
    res["greedy"] = order
    res["status_counts"] = dict(collections.Counter(runs[s][0].split()[0] for s in specs))
    return res


def frontier(model, opcells, exec_by, taken_by, fall_by, limit=400):
    """Walk the static CFG backwards from an unexecuted operator through unexecuted cells and return the
    executed cells that lead into it (with the specs executing them)."""
    preds = model_preds(model)
    seen = set(c.key for c in opcells)
    todo = list(seen)
    hits = {}
    while todo and len(seen) < limit:
        k = todo.pop()
        for pk in preds.get(k, ()):
            if pk in seen:
                continue
            seen.add(pk)
            if pk in exec_by:
                hits[pk] = exec_by[pk]
            else:
                todo.append(pk)
    out = []
    for k, d in sorted(hits.items(), key=lambda kv: len(kv[1])):
        c = model.cells[k]
        ss = sorted(d, key=lambda s: -d[s])
        out.append({"from": model.label(c), "addr": c.addr, "kind": c.kind, "nspecs": len(ss), "specs": ss[:3]})
    return out[:4]


_PREDS = {}


def model_preds(model):
    if id(model) not in _PREDS:
        pr = collections.defaultdict(set)
        for k, c in model.cells.items():
            for s in model.successors(c):
                pr[s].add(k)
        _PREDS[id(model)] = pr
    return _PREDS[id(model)]


# ---------------------------------------------------------------------------------------------------------
# Rendering


def pct(a, b):
    return "%d/%d (%.0f%%)" % (a, b, 100.0 * a / b) if b else "0/0"


def render_md(res, args, summary_only=False):
    L = []
    w = L.append
    w("# PP-BESM compiler coverage\n")
    w("- images: `%s`" % res["images"])
    w("- static model: %s%s" % (res["mode"], "" if res["layout_mismatch"] in (None, 0)
                                 else " (**%d cells disagree with the images**)" % res["layout_mismatch"]))
    w("- specs: %d (compile status: %s)%s" % (res["specs"], ", ".join("%s %d" % kv for kv in sorted(res["status_counts"].items())),
                                             "; not run: " + ", ".join(res["failed"]) if res["failed"] else ""))
    w("- procedure names: PP-1-1 = I-PP-1 (logical), PP-1-2 = II-PP-1 (arithmetic), PP-1-3 = III-PP-1 (economy); "
      "I/II/III-PP-2 = loops / control / distribution (compile-pp's Loop / Control / Distribute)")
    w("- generated %s by `cov.py`; only the compile phase (MP-1 .. IV-PP-3) is measured\n" %
      datetime.datetime.now().strftime("%Y-%m-%d %H:%M"))
    w("Instructions = assembled block cells excluding `empty` template slots (counted separately); local constants "
      "and globals are data and are not counted. Anonymous blocks are attributed to the operator that emitted them. "
      "Branches = cells assembled as Comp / CompWord / CompMod; *both* = taken and fallen through over the suite.\n")
    w("| pass | procedure | operators | instructions | slots | branches both | one-sided | never |")
    w("|---|---|---|---|---|---|---|---|")
    for r in res["procs"]:
        w("| %d | %s | %s | %s | %s | %d | %d | %d |" % (r["pass"], r["book"], pct(r["ops_hit"], r["ops_total"]),
                                                      pct(r["instr_hit"], r["instr_total"]),
                                                      pct(r["slots_hit"], r["slots_total"]),
                                                      r["br_both"], r["br_one"], r["br_never"]))
    t = res["totals"]
    w("| | **total** | %s | %s | %s | %d/%d | %d | %d |\n" % (pct(t["ops_hit"], t["ops_total"]),
                                                          pct(t["instr_hit"], t["instr_total"]),
                                                          pct(t["slots_hit"], t["slots_total"]),
                                                          t["br_both"], t["br_total"], t["br_one"], t["br_never"]))
    if res["other_executed"]:
        ds = sum(o["count"] for o in res["other_executed"] if o["where"] == "DS")
        nonds = [o for o in res["other_executed"] if o["where"] != "DS"]
        w("Executed outside the universe: %d DS steps (bootloader / DS routines)%s.\n" % (
            ds, "; IS cells without code metadata: " + ", ".join("%s@%d×%d" % (o["where"], o["addr"], o["count"]) for o in nonds[:20])
            if nonds else ""))
    if res["meta_mismatch"]:
        w("**%d executed cells carried a different operator number than the layout** (code moved at run time?).\n" % res["meta_mismatch"])
    for cmp_path in (args.compare or []):
        o = json.load(open(cmp_path))
        w("### Comparison with `%s`\n" % o["images"])
        w("specs: %d (compile status: %s)\n" % (o["specs"], ", ".join("%s %d" % kv for kv in sorted(o["status_counts"].items()))))
        w("| procedure | operators: this / other | instructions: this / other | branches both/one/never: this / other |")
        w("|---|---|---|---|")
        other = {r["proc"]: r for r in o["procs"]}
        rows = res["procs"] + [dict(res["totals"], proc="**total**", book="**total**")]
        other["**total**"] = dict(o["totals"], proc="**total**")
        for r in rows:
            q = other.get(r["proc"])
            if not q:
                continue
            w("| %s | %s / %s | %s / %s | %d/%d/%d / %d/%d/%d |" % (
                r["book"], pct(r["ops_hit"], r["ops_total"]), pct(q["ops_hit"], q["ops_total"]),
                pct(r["instr_hit"], r["instr_total"]), pct(q["instr_hit"], q["instr_total"]),
                r["br_both"], r["br_one"], r["br_never"], q["br_both"], q["br_one"], q["br_never"]))
        w("")
    if summary_only:
        return "\n".join(L)

    w("## Never-executed operators\n")
    w("`frontier` = nearest executed cells that statically lead into the operator (via unexecuted code), with the number "
      "of specs executing them and up to 3 of those specs (most executions first).\n")
    cur = None
    for o in res["never_ops"]:
        if o["proc"] != cur:
            cur = o["proc"]
            w("\n### %s\n" % BOOK_NAME.get(cur, cur))
            w("| op | cells | addrs | book description | frontier |")
            w("|---|---|---|---|---|")
        fr = "; ".join("%s (%s, %d specs: %s)" % (f["from"], f["kind"], f["nspecs"], ", ".join(f["specs"]))
                       for f in o["frontier"]) or "no static predecessor (template / data block, or reached only by a computed jump)"
        w("| %d | %d | %s | %s | %s |" % (o["op"], o["cells"], o["addrs"], o["desc"].replace("|", "/"), fr))
    w("\n## One-sided branches\n")
    w("`seen` = the only outcome observed; `missing → target` = where the other outcome would go "
      "(✓ = that target is reached by other paths).\n")
    cur = None
    for b in res["one_sided"]:
        if b["proc"] != cur:
            cur = b["proc"]
            w("\n### %s\n" % BOOK_NAME.get(cur, cur))
            w("| op #idx | addr | kind | seen | specs | missing → target | book description of op |")
            w("|---|---|---|---|---|---|---|")
        w("| %d #%d | %d | %s | %s | %d | %s → %s%s | %s |" % (
            b["op"], b["idx"], b["addr"], b["kind"], b["seen"], b["specs"], b["missing"], b["missing_target"],
            " ✓" if b["missing_target_reached_otherwise"] else "", b["desc"].replace("|", "/")))
    w("\n## Partially executed operators\n")
    w("| procedure | op | missed/cells | missed (idx:kind) |")
    w("|---|---|---|---|")
    for o in res["partial_ops"]:
        w("| %s | %d | %d/%d | %s |" % (BOOK_NAME.get(o["proc"], o["proc"]), o["op"], o["missed"], o["cells"],
                                     " ".join("%d:%s" % (i, k) for i, k in zip(o["missed_idx"], o["missed_kinds"]))))
    w("\n## Per-spec contribution\n")
    w("`uniq` = instructions / branch outcomes covered by no other spec. Greedy cover order (spec: new items): " +
      ", ".join("%s +%d" % (g["spec"], g["gain"]) for g in res["greedy"]) + "\n")
    w("| spec | compile | steps | instr | outcomes | uniq instr | uniq outcomes | uniquely-reached code |")
    w("|---|---|---|---|---|---|---|---|")
    for r in sorted(res["per_spec"], key=lambda r: (-(r["uniq_instr"] + r["uniq_outcomes"]), r["spec"])):
        w("| %s | %s | %d | %d | %d | %d | %d | %s |" % (r["spec"], r["status"], r["steps"], r["instr"], r["outcomes"],
                                                     r["uniq_instr"], r["uniq_outcomes"], ", ".join(r["uniq_where"])))
    if res["warnings"]:
        w("\n## Warnings\n")
        for x in res["warnings"][:50]:
            w("- " + x)
    return "\n".join(L)


# ---------------------------------------------------------------------------------------------------------


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--images", default=DEFAULT_IMAGES, help="dir with boot.txt, mp1-3.txt, pp1-3.sm")
    ap.add_argument("--layout", help="layout dump (hs/Dump.hs output) matching the images")
    ap.add_argument("--cpp", help="compile-pp checkout matching the images: dump its layout (stack runghc) "
                                  "and read its op descriptions")
    ap.add_argument("--src", help="compile-pp src/Besm dir for op descriptions (default: <cpp>/src/Besm)")
    ap.add_argument("--specs", nargs="*", default=[DEFAULT_SPECS], help="spec .toml / .pp files or directories")
    ap.add_argument("--out", default=os.path.join(HERE, "out"), help="output dir (report.md, report.json, runs/)")
    ap.add_argument("--tracer", default=DEFAULT_TRACER)
    ap.add_argument("--pp-besm", default=os.environ.get("PP_BESM") or
                    (sorted(glob.glob(os.path.join(REPO, "pp-besm", ".stack-work", "install", "*", "*", "*", "bin", "pp-besm"))) or [None])[-1])
    ap.add_argument("--jobs", type=int, default=os.cpu_count())
    ap.add_argument("--max-steps", type=int, default=2_000_000, help="same budget as the harness")
    ap.add_argument("--timeout", type=float, default=300)
    ap.add_argument("--reuse", action="store_true", help="reuse existing .cov files in <out>/runs")
    ap.add_argument("--include-skipped", action="store_true")
    ap.add_argument("--summary-only", action="store_true", help="only the summary table in report.md")
    ap.add_argument("--compare", nargs="*", help="report.json of another run to compare against (summary table)")
    args = ap.parse_args()
    args.beta_cr = beta_cr(args.images)

    os.makedirs(args.out, exist_ok=True)
    rundir = os.path.join(args.out, "runs")
    os.makedirs(rundir, exist_ok=True)

    layout = args.layout
    if not layout and args.cpp:
        layout = os.path.join(args.out, "layout.txt")
        if not (args.reuse and os.path.exists(layout)):
            with open(layout, "w") as f:
                r = subprocess.run(["stack", "runghc", "--", "-iapp", os.path.join(HERE, "hs", "Dump.hs")],
                                   cwd=args.cpp, stdout=f, stderr=subprocess.PIPE, text=True)
            if r.returncode != 0:
                sys.exit("layout dump failed:\n" + r.stderr[-2000:])
    src = args.src or (os.path.join(args.cpp, "src", "Besm") if args.cpp else None)

    model = Model(args.images, layout)
    for x in model.warnings[:10]:
        print("warning:", x, file=sys.stderr)
    descs = op_descriptions(src)

    specs = load_specs(args.specs, args.include_skipped)
    runs, failed = {}, []
    with cf.ThreadPoolExecutor(args.jobs) as ex:
        futs = [ex.submit(run_spec, s, args, rundir) for s in specs]
        for fu in cf.as_completed(futs):
            name, covf, err = fu.result()
            if err:
                failed.append("%s (%s)" % (name, err))
            else:
                runs[name] = read_cov(covf)
    res = build_report(model, runs, descs, args, failed)
    with open(os.path.join(args.out, "report.json"), "w") as f:
        json.dump(res, f, indent=1)
    md = render_md(res, args, args.summary_only)
    with open(os.path.join(args.out, "report.md"), "w") as f:
        f.write(md + "\n")
    t = res["totals"]
    print("%d specs; operators %s, instructions %s, branches both %d / one-sided %d / never %d of %d -> %s" % (
        res["specs"], pct(t["ops_hit"], t["ops_total"]), pct(t["instr_hit"], t["instr_total"]),
        t["br_both"], t["br_one"], t["br_never"], t["br_total"], os.path.join(args.out, "report.md")))


if __name__ == "__main__":
    main()
