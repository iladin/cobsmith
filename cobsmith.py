#!/usr/bin/env python3
"""
cobsmith -- a random COBOL program generator, in the spirit of csmith.

csmith (https://github.com/csmith-project/csmith) generates random,
well-formed C programs to stress compilers, optimizers and static analysers.
cobsmith does the same for COBOL:

  * every program it emits is complete, syntactically valid COBOL-85,
  * it dodges the runtime pitfalls that would make random programs
    useless as tests: no division by zero, bounded loops only, in-range
    table subscripts, type-consistent MOVEs, no GO TO spaghetti,
  * output is fully controlled by a seed, so any failure reproduces.

Usage:
    python cobsmith.py                          # one random program on stdout
    python cobsmith.py --seed 7 --statements 60 --check
    python cobsmith.py --programs 100 --outdir out/
"""

import argparse
import os
import random
import re
import sys

WORDS = ["CUSTOMER", "ORDER", "TOTAL", "BALANCE", "INVOICE", "PARTS", "PRICE",
         "AMOUNT", "RECORD", "FIELD", "ITEM", "SUM", "COUNT", "STATUS", "FLAG",
         "NAME", "CODE", "VALUE", "RATE", "TAX", "QTY", "PAYMENT", "ACCOUNT",
         "LINE", "DETAIL", "HEADER", "TRAILER", "BATCH", "RUN", "REPORT"]

COMMENTS = ["sanity check", "defensive path", "edge case", "regression",
            "happy path", "tolerance", "guard clause", "boundary test",
            "smoke test", "fuzz surface", "odd corner", "known-bad input"]


class Var:
    __slots__ = ("name", "kind", "pic", "int_digits", "frac_digits",
                 "signed", "usage", "zero", "ro")

    def __init__(self, name, kind, pic, int_digits, frac_digits=0,
                 signed=False, usage=None, zero=False, ro=False):
        self.name = name
        self.kind = kind            # 'num' | 'alpha'
        self.pic = pic
        self.int_digits = int_digits
        self.frac_digits = frac_digits
        self.signed = signed
        self.usage = usage
        self.zero = zero          # loop counters must start at 0
        self.ro = ro              # read-only: controlled by PERFORM/VARYING

    def __repr__(self):
        return f"<{self.kind} {self.name} {self.pic}>"


class Cobsmith:
    def __init__(self, rng, statements, tables=True):
        self.rng = rng
        self.budget = statements      # number of statements to generate
        self.lines = []               # PROCEDURE DIVISION lines
        self.depth = 0
        self.num = []                 # numeric variables
        self.alpha = []               # alphanumeric variables
        self.arrays = []              # dicts: group/item/sub vars, count
        self.scopes = []              # stack of {sub-name: array} dicts
        self.used = set()
        self.tables = tables
        self.paras = []
        self.current_para = None

    # ------------------------------------------------------------------ names
    def new_name(self, prefix):
        rng = self.rng
        while True:
            tail = "".join(rng.choice("ABCDEFGHJKLMNPQRSTUVWXYZ")
                           for _ in range(3))
            name = f"{prefix}-{tail}{rng.randint(1, 99)}"
            if name not in self.used and len(name) <= 24:
                self.used.add(name)
                return name

    # ------------------------------------------------------------ output io
    def fit(self, line, limit=72):
        """Fixed-format COBOL: keep lines <= 72 columns by wrapping at
        whitespace outside string literals.  A continuation line may start
        anywhere in area B (col >= 12), so ind+8 is legal."""
        if len(line) <= limit:
            return [line]
        stripped = line.lstrip(" ")
        ind = len(line) - len(stripped)
        words = re.findall(r'"[^"]*"|\S+', stripped)
        maxw = max((len(w) for w in words), default=0)
        # continuation lines just need to start in area B (col >= 12);
        # cap the indent so even the longest word fits within the limit
        cont = " " * min(ind + 8, max(12, limit - maxw))
        parts = re.findall(r'"[^"]*"|\S+|\s+', stripped)
        out = []
        cur = " " * ind
        for p in parts:
            if len(cur) + len(p) > limit and cur.strip() and p.strip():
                out.append(cur.rstrip())
                cur = cont
            cur += p
        if cur.strip():
            out.append(cur.rstrip())
        return out

    def emit(self, text, ind=None):
        if ind is None:
            ind = 12 + 4 * self.depth
        self.lines.extend(self.fit(" " * ind + text))

    def comment(self, text):
        self.lines.append(" " * 8 + f"*> {text}")

    def ensure_period(self):
        """Terminate a trailing scope terminator with a period.

        A paragraph name (or the next paragraph header) may not directly
        follow an unterminated sentence, so a paragraph whose last
        statement is END-IF / END-PERFORM / END-EVALUATE / END-STRING
        needs an explicit period (GnuCOBOL requires it; it is valid
        COBOL everywhere)."""
        i = len(self.lines) - 1
        while i >= 0 and self.lines[i].strip().startswith("*>"):
            i -= 1
        if i < 0:
            return
        last = self.lines[i].rstrip()
        if last.endswith(("END-IF", "END-PERFORM", "END-EVALUATE",
                          "END-STRING")):
            self.lines[i] = last + "."

    def finish(self, top):
        """Top-level simple statements end with a period."""
        if top:
            last = self.lines.pop() + "."
            self.lines.extend(self.fit(last))

    # --------------------------------------------------------------- literals
    def num_literal(self, var=None, nonzero=False):
        rng = self.rng
        if var is not None and var.kind == "num":
            d, f = max(var.int_digits, 1), var.frac_digits
        else:
            d, f = rng.randint(1, 4), 0
        lo = 1 if nonzero else 0
        s = str(rng.randint(lo, 10 ** d - 1))
        if f:
            s += "." + str(rng.randint(0, 10 ** f - 1)).zfill(f)
        if var is not None and var.signed and rng.random() < 0.4:
            s = "-" + s
        return s

    def alpha_literal(self, var=None):
        rng = self.rng
        w = rng.choice(WORDS)
        if var is not None and var.kind == "alpha":
            w = w[:max(var.int_digits, 1)]
        return w

    # ---------------------------------------------------------- data section
    def rand_pic_num(self):
        rng = self.rng
        signed = rng.random() < 0.3
        if rng.random() < 0.4:
            d = rng.randint(2, 6)
            pic = "9" * d
        else:
            d = rng.randint(2, 7)
            pic = f"9({d})"
        frac = 0
        if rng.random() < 0.3:
            frac = rng.randint(1, 3)
            pic += "V" + "9" * frac
        usage = "COMP-3" if rng.random() < 0.12 else None
        if signed:
            pic = "S" + pic
        return pic, d, frac, signed, usage

    def add_num_var(self, prefix="WS-NUM"):
        name = self.new_name(prefix)
        pic, d, frac, signed, usage = self.rand_pic_num()
        v = Var(name, "num", pic, d, frac, signed, usage)
        self.num.append(v)
        return v

    def add_alpha_var(self, prefix="WS-TXT"):
        name = self.new_name(prefix)
        n = self.rng.choice([5, 6, 8, 10, 12, 15, 20])
        v = Var(name, "alpha", f"X({n})", n)
        self.alpha.append(v)
        return v

    def add_array(self):
        rng = self.rng
        # items are numeric: they are only ever referenced from numeric
        # contexts (arithmetic operands, loop subscripts)
        pic, d, frac, signed, usage = self.rand_pic_num()
        kind = "num"
        name = self.new_name("WS-ARR")
        item = Var(f"{name}-ITEM", kind, pic, d, frac, signed, usage)
        sub = Var(self.new_name("WS-SUB"), "num", "9(3)", 3, ro=True)
        grp = Var(self.new_name("WS-GRP"), "grp", "", 0)
        arr = {"group": grp, "item": item, "sub": sub,
               "count": rng.randint(3, 10), "kind": kind}
        self.arrays.append(arr)
        return arr

    def build_data(self):
        rng = self.rng
        for _ in range(rng.randint(3, 7)):
            self.add_num_var()
        for _ in range(rng.randint(2, 4)):
            self.add_alpha_var()
        if self.tables and rng.random() < 0.85:
            for _ in range(rng.randint(1, 2)):
                self.add_array()

    def initial_value(self, v):
        if v.zero:
            return "0"
        if v.kind == "num":
            return self.num_literal(v)
        return f'"{self.alpha_literal(v)}"'

    def decl_lines(self):
        out = []
        for v in self.num + self.alpha:
            tail = f" {v.usage}" if v.usage else ""
            out.append(f"            01 {v.name} PIC {v.pic}{tail} "
                       f"VALUE {self.initial_value(v)}.")
        for a in self.arrays:
            g, item, sub = a["group"], a["item"], a["sub"]
            tail = f" {item.usage}" if item.usage else ""
            out.append(f"            01 {g.name}.")
            out.append(f"               05 {item.name} PIC {item.pic}{tail} "
                       f"OCCURS {a['count']} TIMES.")
            out.append(f"            01 {sub.name} PIC 9(3) VALUE 0.")
        return out

    # -------------------------------------------------------------- operands
    def active_subs(self):
        out = []
        for sc in self.scopes:
            out.extend(sc.items())
        return out

    def num_operand(self):
        rng = self.rng
        # only numeric table items may appear in numeric contexts
        subs = [t for t in self.active_subs() if t[1]["item"].kind == "num"]
        r = rng.random()
        if subs and r < 0.3:
            sub, arr = rng.choice(subs)
            return f"{arr['item'].name}({sub})"
        if r < 0.65:
            return rng.choice(self.num).name
        return self.num_literal()

    def expr(self, depth=0):
        rng = self.rng
        if depth >= 2 or rng.random() < 0.25:
            return self.num_operand()
        op = rng.choice(["+", "-", "*", "/"])
        a = self.expr(depth + 1)
        b = self.expr(depth + 1)
        if op == "/":
            b = self.num_literal(nonzero=True)   # never divide by zero
        s = f"{a} {op} {b}"
        if rng.random() < 0.3:
            s = f"({s})"
        return s

    def cond(self, depth=0):
        rng = self.rng
        if self.alpha and rng.random() < 0.25:
            v = rng.choice(self.alpha)
            op = rng.choice(["=", "IS EQUAL TO", "IS NOT EQUAL TO"])
            s = f'{v.name} {op} "{self.alpha_literal(v)}"'
        else:
            v = rng.choice(self.num)
            op = rng.choice([">", "<", ">=", "<=", "=",
                             "IS GREATER THAN", "IS LESS THAN",
                             "IS EQUAL TO"])
            nsubs = [t for t in self.active_subs()
                     if t[1]["item"].kind == "num"]
            if nsubs and rng.random() < 0.2:
                sub, arr = rng.choice(nsubs)
                operand = f"{arr['item'].name}({sub})"
            elif rng.random() < 0.6:
                operand = rng.choice(self.num).name
            else:
                operand = self.num_literal()
            s = f"{v.name} {op} {operand}"
        if depth < 1 and rng.random() < 0.25:
            conj = rng.choice(["AND", "OR"])
            s = f"{self.cond(depth + 1)} {conj} {self.cond(depth + 1)}"
        return s

    # ------------------------------------------------------------ statements
    def pick_num(self):
        """Numeric destination: never a loop counter or subscript, which are
        controlled by their own PERFORM/VARYING machinery and must not be
        clobbered by random statements (that could cause infinite loops)."""
        cands = [v for v in self.num if not v.ro]
        if not cands:
            return self.rng.choice(self.num)
        return self.rng.choice(cands)

    def body_stmts(self, n):
        self.stmt(False)                      # blocks always get >= 1 stmt
        for _ in range(n - 1):
            if self.budget <= 0:
                break
            self.stmt(False)

    def stmt(self, top):
        self.budget -= 1
        # circuit breakers: never nest blocks absurdly deep, and never
        # recurse forever if the budget is exhausted deep inside blocks
        if self.depth >= 6 or self.budget < -200:
            return self.s_move(top)
        rng = self.rng
        choices = (["move"] * 18 + ["arith"] * 14 + ["compute"] * 10 +
                   ["display"] * 10 + ["if"] * 12 + ["loop_until"] * 8)
        if self.tables:
            choices += ["loop_varying"] * 6
        choices += ["evaluate"] * 4
        if self.alpha:
            choices += ["inspect"] * 3
        if len(self.alpha) >= 2:
            choices += ["string"] * 3
        if self.paras:
            choices += ["perform_para"] * 3
        kind = rng.choice(choices)
        handler = getattr(self, "s_" + kind, None)
        if handler is None:
            return self.s_move(top)
        handler(top)

    def s_move(self, top):
        rng = self.rng
        if rng.random() < 0.5:
            d = self.pick_num()
            if rng.random() < 0.5:
                s = rng.choice(self.num).name
            else:
                s = self.num_literal(d)
        else:
            d = rng.choice(self.alpha)
            if rng.random() < 0.7:
                s = f'"{self.alpha_literal(d)}"'
            else:
                s = rng.choice(self.alpha).name
        self.emit(f"MOVE {s} TO {d.name}")
        self.finish(top)

    def s_arith(self, top):
        rng = self.rng
        op = rng.choice(["add", "subtract", "multiply", "divide"])
        a = self.num_operand()
        c = self.pick_num()
        if op == "add":
            r = rng.random()
            if r < 0.4:
                self.emit(f"ADD {a} TO {c.name}")
            elif r < 0.75:
                self.emit(f"ADD {a} {self.num_operand()} TO {c.name}")
            else:
                self.emit(f"ADD {a} TO {self.pick_num().name} "
                          f"GIVING {c.name}")
        elif op == "subtract":
            b = self.pick_num().name
            if rng.random() < 0.5:
                self.emit(f"SUBTRACT {a} FROM {b}")
            else:
                self.emit(f"SUBTRACT {a} FROM {b} GIVING {c.name}")
        elif op == "multiply":
            if rng.random() < 0.5:
                # GIVING form: the multiplier may be a literal
                self.emit(f"MULTIPLY {a} BY {self.num_operand()} "
                          f"GIVING {c.name}")
            else:
                # in-place form: both operands must be numeric names
                self.emit(f"MULTIPLY {self.pick_num().name} "
                          f"BY {self.pick_num().name}")
        else:
            b = self.num_literal(nonzero=True)   # divisor never zero
            if rng.random() < 0.7:
                self.emit(f"DIVIDE {a} BY {b} GIVING {c.name}")
            else:
                d = self.pick_num()
                self.emit(f"DIVIDE {a} BY {b} GIVING {c.name} "
                          f"REMAINDER {d.name}")
        self.finish(top)

    def s_compute(self, top):
        c = self.pick_num()
        self.emit(f"COMPUTE {c.name} = {self.expr()}")
        self.finish(top)

    def s_display(self, top):
        rng = self.rng
        parts = []
        for _ in range(rng.randint(1, 2)):
            if rng.random() < 0.5:
                parts.append(rng.choice(self.num + self.alpha).name)
            elif parts or rng.random() < 0.5:
                parts.append(self.num_literal())
            else:
                parts.append(f'"{self.alpha_literal()}"')
        self.emit("DISPLAY " + " ".join(parts))
        self.finish(top)

    def s_if(self, top):
        self.emit(f"IF {self.cond()}")
        self.depth += 1
        self.body_stmts(self.rng.randint(1, 3))
        if self.rng.random() < 0.35:
            self.emit("ELSE")
            self.body_stmts(self.rng.randint(1, 2))
        self.depth -= 1
        self.emit("END-IF")

    def s_loop_until(self, top):
        rng = self.rng
        ctr = Var(self.new_name("WS-CTR"), "num", "9(5)", 5, zero=True, ro=True)
        self.num.append(ctr)
        limit = rng.randint(2, 12)
        self.emit(f"PERFORM UNTIL {ctr.name} > {limit}")
        self.depth += 1
        self.body_stmts(rng.randint(1, 3))
        self.emit(f"ADD 1 TO {ctr.name}")
        self.depth -= 1
        self.emit("END-PERFORM")

    def s_loop_varying(self, top):
        rng = self.rng
        if not self.arrays:
            if not self.tables:
                return self.s_loop_until(top)
            self.add_array()
        active = {name for name, _ in self.active_subs()}
        cands = [a for a in self.arrays if a["sub"].name not in active]
        if not cands:
            self.add_array()
            cands = self.arrays
        arr = rng.choice(cands)
        sub = arr["sub"]
        step = rng.choice([1, 1, 2])
        self.emit(f"PERFORM VARYING {sub.name} FROM 1 BY {step} "
                  f"UNTIL {sub.name} > {arr['count']}")
        self.scopes.append({sub.name: arr})
        self.depth += 1
        self.body_stmts(rng.randint(1, 3))
        self.depth -= 1
        self.scopes.pop()
        self.emit("END-PERFORM")

    def simple_stmt(self, top):
        rng = self.rng
        kind = rng.choice(["move", "display", "arith"])
        getattr(self, "s_" + kind)(top)

    def s_evaluate(self, top):
        rng = self.rng
        v = rng.choice(self.num)
        self.emit(f"EVALUATE {v.name}")
        self.depth += 1
        for _ in range(rng.randint(2, 3)):
            self.emit(f"WHEN {self.num_literal()}")
            self.depth += 1
            self.simple_stmt(False)
            self.depth -= 1
        self.emit("WHEN OTHER")
        self.depth += 1
        self.simple_stmt(False)
        self.depth -= 1
        self.depth -= 1
        self.emit("END-EVALUATE")

    def s_inspect(self, top):
        rng = self.rng
        asubs = [t for t in self.active_subs()
                 if t[1]["item"].kind == "alpha"]
        if asubs and rng.random() < 0.3:
            sub, arr = rng.choice(asubs)
            v = f"{arr['item'].name}({sub})"
        else:
            v = rng.choice(self.alpha).name
        c = self.pick_num()
        ch = rng.choice("ABCTUX0123456789")
        self.emit(f'INSPECT {v} TALLYING {c.name} FOR ALL "{ch}"')
        self.finish(top)

    def s_string(self, top):
        rng = self.rng
        asubs = [t for t in self.active_subs()
                 if t[1]["item"].kind == "alpha"]
        if asubs and rng.random() < 0.3:
            sub, arr = rng.choice(asubs)
            a = f"{arr['item'].name}({sub})"
        else:
            a = rng.choice(self.alpha).name
        c = rng.choice(self.alpha)
        self.emit(f"STRING {a} DELIMITED BY SIZE")
        self.emit(f'       "{self.alpha_literal()}" DELIMITED BY SIZE')
        self.emit(f"       INTO {c.name}")
        self.emit("END-STRING")

    def s_perform_para(self, top):
        rng = self.rng
        # forward references only -> the PERFORM graph stays acyclic,
        # so paragraph recursion can never blow the runtime stack
        idx = self.paras.index(self.current_para) if self.current_para else -1
        cands = self.paras[idx + 1:]
        if not cands:
            return self.s_move(top)
        self.emit(f"PERFORM {rng.choice(cands)}")
        self.finish(top)

    # ---------------------------------------------------------- procedure div
    def gen_procedure(self):
        rng = self.rng
        n_paras = rng.randint(2, 4)
        self.paras = [f"P{i:02d}-LOGIC" for i in range(1, n_paras + 1)]
        total = self.budget
        para_share = max(1, total // 2)

        # main logic
        while self.budget > para_share:
            self.stmt(True)
            if rng.random() < 0.05:
                self.comment(rng.choice(COMMENTS))
        if not any(l.strip().startswith("PERFORM P") for l in self.lines):
            self.emit(f"PERFORM {rng.choice(self.paras)}")
            self.finish(True)
        self.ensure_period()

        # split the remaining budget between paragraphs
        shares = []
        rem = para_share
        for i in range(n_paras):
            if i == n_paras - 1:
                s = rem
            else:
                s = rng.randint(1, max(1, rem - (n_paras - i - 1)))
                rem -= s
            shares.append(s)
        for name, share in zip(self.paras, shares):
            self.current_para = name
            # conventional paragraph header: name followed by a period
            # (required by GnuCOBOL, universally accepted elsewhere)
            self.emit(f"{name}.", ind=8)
            target = self.budget - share
            while self.budget > target:
                self.stmt(True)
                if rng.random() < 0.05:
                    self.comment(rng.choice(COMMENTS))
            self.ensure_period()
        self.current_para = None

    # ---------------------------------------------------------------- driver
    def generate(self, program_id, seed_info=""):
        self.build_data()
        self.gen_procedure()
        out = []
        out.append("       IDENTIFICATION DIVISION.")
        out.append(f"       PROGRAM-ID. {program_id}.")
        out.append("       AUTHOR. cobsmith.")
        if seed_info:
            out.append(" " * 6 + f"*> {seed_info}")
        out.append("       DATA DIVISION.")
        out.append("       WORKING-STORAGE SECTION.")
        out.extend(self.decl_lines())
        out.append("       PROCEDURE DIVISION.")
        out.extend(self.lines)
        out.append("            STOP RUN.")
        wrapped = [l for line in out for l in self.fit(line)]
        return "\n".join(wrapped) + "\n"


RESERVED = {
    "ADD", "ALL", "AND", "AUTHOR", "BY", "CALL", "COMPUTE", "COMP-3",
    "DATA", "DELIMITED", "DIVIDE", "DIVISION", "DISPLAY", "ELSE",
    "END-EVALUATE", "END-IF", "END-PERFORM", "END-STRING", "EQUAL",
    "EVALUATE", "EXIT", "FOR", "FROM", "GIVING", "GREATER", "HIGH-VALUES",
    "IDENTIFICATION", "IF", "INSPECT", "INTO", "IS", "LESS", "LOW-VALUES",
    "MOVE", "MULTIPLY", "NOT", "OCCURS", "OR", "OTHER", "PERFORM",
    "PIC", "PICTURE", "PROCEDURE", "PROGRAM-ID", "REMAINDER", "ROUNDED",
    "RUN", "SECTION", "SET", "SIZE", "STOP", "STRING", "SUBTRACT",
    "TALLYING", "THAN", "THEN", "TIMES", "TO", "UNTIL", "UP", "USAGE",
    "VALUE", "VALUES", "VARYING", "WHEN", "WITH", "WORKING-STORAGE",
    "ZERO",
    "ZEROES", "ZEROS",
}


def check_balance(text):
    """Structural sanity check: every opened block must be closed."""
    stack = []
    for lineno, raw in enumerate(text.splitlines(), 1):
        s = raw.strip()
        if not s:
            continue
        head = s.split()[0].rstrip(".") if s.split() else ""
        if head == "IF":
            stack.append(("IF", lineno))
        elif head == "PERFORM" and (" UNTIL " in s or " VARYING " in s):
            stack.append(("PERFORM", lineno))
        elif head == "EVALUATE":
            stack.append(("EVALUATE", lineno))
        elif head == "STRING":
            stack.append(("STRING", lineno))
        elif head in ("END-IF", "END-PERFORM", "END-EVALUATE", "END-STRING"):
            want = {"END-IF": "IF", "END-PERFORM": "PERFORM",
                    "END-EVALUATE": "EVALUATE", "END-STRING": "STRING"}[head]
            if not stack or stack[-1][0] != want:
                return f"line {lineno}: unexpected {head}"
            stack.pop()
    if stack:
        return f"unclosed {stack[-1][0]} opened at line {stack[-1][1]}"
    return None


def check_program(text):
    """Full structural validation:
      1. every IF/PERFORM/EVALUATE/STRING block is closed,
      2. every identifier used in the PROCEDURE DIVISION is declared,
      3. no division-by-zero literal survives."""
    err = check_balance(text)
    if err:
        return err

    declared = set()
    in_proc = False
    for raw in text.splitlines():
        s = raw.strip()
        if s.startswith("PROCEDURE DIVISION."):
            in_proc = True
            continue
        m = re.match(r"^\d{2}\s+([A-Za-z][A-Za-z0-9-]*)", s)
        if m and not in_proc:
            declared.add(m.group(1))
        elif in_proc and raw.startswith(" " * 8) \
                and not raw.startswith(" " * 12):
            # area-A line in the procedure: a paragraph name (may end in '.')
            w = s.split()[0].rstrip(".") if s else ""
            if re.fullmatch(r"[A-Za-z][A-Za-z0-9-]*", w) \
                    and w.upper() not in RESERVED:
                declared.add(w)

    proc_start = text.find("PROCEDURE DIVISION.")
    proc = re.sub(r'"[^"]*"', " ", text[proc_start:])
    for raw in proc.splitlines()[1:]:
        s = raw.strip()
        if not s or s.startswith("*>"):
            continue
        for tok in re.findall(r"[A-Za-z][A-Za-z0-9-]*", s):
            u = tok.upper()
            if u in RESERVED or u in declared:
                continue
            return f"undeclared identifier {tok!r} in: {s}"

    if re.search(r"/\s*0\b", proc):
        return "division by zero literal"
    return None


def main(argv=None):
    ap = argparse.ArgumentParser(
        description="cobsmith: generate random, well-formed COBOL programs "
                    "(the csmith idea, applied to COBOL).")
    ap.add_argument("--seed", type=int, default=None,
                    help="base RNG seed (default: random)")
    ap.add_argument("--statements", type=int, default=40,
                    help="approximate statement budget per program (default 40)")
    ap.add_argument("--programs", type=int, default=1,
                    help="how many programs to emit (default 1)")
    ap.add_argument("--outdir", default=None,
                    help="write programs to files in this directory")
    ap.add_argument("--no-tables", action="store_true",
                    help="do not generate tables / VARYING loops")
    ap.add_argument("--check", action="store_true",
                    help="run structural validation (block balance, "
                         "declaration check, no div-by-zero) and report it")
    ap.add_argument("--prefix", default="COBRAND",
                    help="PROGRAM-ID prefix (default COBRAND)")
    args = ap.parse_args(argv)

    base_seed = args.seed if args.seed is not None \
        else random.randrange(1 << 30)

    for i in range(args.programs):
        seed = base_seed + i
        rng = random.Random(seed)
        gen = Cobsmith(rng, args.statements, tables=not args.no_tables)
        pid = f"{args.prefix}-{seed:08d}-{rng.randint(10, 99)}"
        text = gen.generate(pid, seed_info=f"cobsmith seed={seed}")
        if args.check:
            err = check_program(text)
            status = "OK" if err is None else f"FAIL: {err}"
            print(f"seed {seed}: {status}")
            if err is not None and not args.outdir:
                continue
        if args.outdir:
            os.makedirs(args.outdir, exist_ok=True)
            path = os.path.join(args.outdir, pid + ".cbl")
            with open(path, "w", newline="\r\n") as fh:
                fh.write(text)
            print(f"wrote {path} (seed {seed})")
        else:
            print(text, end="")
    return 0


if __name__ == "__main__":
    sys.exit(main())
