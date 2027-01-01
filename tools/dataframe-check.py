#!/usr/bin/env python3
"""Compare nl-dataframe with pandas on random frames and chains of operations.

usage: dataframe-check.py [--cases N] [--seed S] [--impl nelisp|emacs|both]
                          [--tamper] [--keep]

NELISP and EMACS name the runtimes.  Needs pandas.  Each case makes a frame
(some from CSV text written by pandas) and a second one, applies a chain of
operations here and with pandas, and compares names, types, order, missing
values and numbers (int equal, float within 1e-9).

Differences by decision, which the pandas side is adjusted for:
  - missing keys match nothing in joins (pandas matches them);
  - joins keep the order of the left rows, then of the right, also for right
    and outer joins (pandas sorts outer keys, keeps the right order for right);
  - a comparison with missing is false, also /= and not-in (pandas: true);
  - missing is a group of its own, and value counts keep it (pandas drops it);
  - int columns with missing values stay int (nullable dtypes are used);
  - share of a zero sum is missing (pandas: inf or nan);
  - outer and right joins have one key column holding either side's key, as
    pandas does for equal key names;
  - pivot, cross table and resample are compared on rows with all keys present
    (here missing is a key of its own);
  - rolling sum, mean, var and std are compared with plain Python (fsum and
    fractions): pandas carries rounding errors from window to window;
  - correlation and covariance are compared with exact fractions;
  - rows that are all missing at the end of a sheet are not read;
  - an empty string in a workbook is missing, as for pandas.
"""

import argparse
import calendar
import datetime
import fractions
import io
import json
import math
import os
import random
import shutil
import subprocess
import sys
import tempfile

import pandas as pd

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DTYPE = {"int": "Int64", "float": "Float64", "string": "object",
         "bool": "boolean", "date": "Int64", "any": "object"}
EPOCH = datetime.date(1970, 1, 1)
# Where the workbooks of a run are written.
WORK = [""]
STRINGS = ["a", "b", "c", "ab", "a b", "東京", "とうきょう", "ｱｲ", "売上 計",
           "%s", "100%", "x|y", "c,d", 'q"q', "Z", "é", "line\nbreak", "  "]


# ---------------------------------------------------------------- Lisp text

def lisp_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def lisp(x):
    if x is None:
        return "nil"
    if x is True:
        return "t"
    if x is False:
        return ":false"
    if isinstance(x, str):
        return lisp_string(x)
    if isinstance(x, float):
        return repr(x)
    return str(x)


def lisp_list(items):
    return "(" + " ".join(items) + ")"


def lisp_names(names):
    return "'" + lisp_list([lisp_string(n) for n in names])


RUNNER = r""";;; -*- lexical-binding: t; -*-
(require 'nl-dataframe)
(require 'nl-dataframe-group)
(require 'nl-dataframe-csv)
(require 'nl-dataframe-show)
(require 'nl-dataframe-time)
(require 'nl-dataframe-reshape)
(require 'nl-dataframe-window)
(require 'nl-dataframe-json)
(require 'nl-dataframe-xlsx)
(defun chk-str (s)
  (concat "\""
          (mapconcat (lambda (c)
                       (cond ((eq c ?\\) "\\\\")
                             ((eq c ?\") "\\\"")
                             ((< c 32) (format "\\u%04x" c))
                             (t (char-to-string c))))
                     s "")
          "\""))
(defun chk-val (x)
  (cond ((null x) "null")
        ((eq x t) "true")
        ((eq x :false) "false")
        ((integerp x) (number-to-string x))
        ((floatp x) (cond ((/= x x) "NaN")
                          ((= x 1.0e+INF) "Infinity")
                          ((= x -1.0e+INF) "-Infinity")
                          (t (number-to-string x))))
        ((stringp x) (chk-str x))
        (t (chk-str (prin1-to-string x)))))
(defun chk-frame (f)
  (concat "["
          (mapconcat
           (lambda (name)
             (concat "[" (chk-str name) ","
                     (chk-str (symbol-name (nl-dataframe-type f name))) ",["
                     (mapconcat #'chk-val (append (nl-dataframe-column-ref f name) nil) ",")
                     "]]"))
           (nl-dataframe-names f) ",")
          "]"))
(defun chk-run (id thunk)
  (princ (concat (number-to-string id) "\t"
                 (condition-case e (chk-frame (funcall thunk))
                   (error (concat "{\"error\":" (chk-str (prin1-to-string e)) "}")))
                 "\n")))
"""


# ---------------------------------------------------------------- frames

class Table:
    """A pandas frame with the logical types of its columns."""

    def __init__(self, df, types):
        self.df = df.reset_index(drop=True)
        self.types = dict(types)

    def names(self):
        return list(self.df.columns)

    def of(self, *kinds):
        return [n for n in self.names() if self.types[n] in kinds]

    def values(self, name):
        column = self.df[name]
        # In a column of objects NaN is a value, not a missing one.
        plain = column.dtype == object
        return [None if (x is None or x is pd.NA or (not plain and pd.isna(x)))
                else (x.item() if hasattr(x, "item") else x)
                for x in column]


def series(values, kind):
    return pd.Series(values, dtype=DTYPE[kind])


def random_value(rng, kind):
    if kind == "int":
        return rng.choice([rng.randint(-3, 3), rng.randint(-10**6, 10**6),
                           rng.choice([0, 1, 2**40, -2**40])])
    if kind == "float":
        return rng.choice([rng.randint(-3, 3) / 2.0, round(rng.uniform(-1000, 1000), 3),
                           rng.uniform(-1, 1), 0.1 + 0.2, -0.0])
    if kind == "string":
        return rng.choice(STRINGS[:rng.choice([3, 6, len(STRINGS)])])
    if kind == "bool":
        return rng.random() < 0.5
    return rng.choice([rng.randint(20000, 20006), rng.randint(20000, 20500),
                       rng.randint(-3000, 30000)])


def random_column(rng, kind, rows):
    missing = rng.choice([0, 0, 0.15, 0.4])
    pool = [random_value(rng, kind) for _ in range(rng.choice([1, 3, 8, 60]))]
    return [None if rng.random() < missing else rng.choice(pool) for _ in range(rows)]


def random_table(rng, names_kinds, rows):
    data = {n: series(random_column(rng, k, rows), k) for n, k in names_kinds}
    return Table(pd.DataFrame(data, index=range(rows)), dict(names_kinds))


def make_form(table):
    parts = []
    for name in table.names():
        kind = table.types[name]
        cells = " ".join(lisp(v) for v in table.values(name))
        parts.append("%s (vector %s)" % (lisp_string(name), cells))
    types = lisp_list(["(%s . %s)" % (lisp_string(n), table.types[n])
                       for n in table.names()])
    return "(nl-dataframe-make %s :types '%s)" % (" ".join(parts), types)


def csv_form(table):
    """The frame read from the CSV text pandas writes, or None."""
    for name in table.names():
        values = table.values(name)
        kind = table.types[name]
        if all(v is None for v in values):
            return None
        if kind == "string" and any(v is not None and v.strip() == "" and v == ""
                                    for v in values):
            return None
    out = pd.DataFrame({
        n: (pd.Series([None if v is None else
                       (pd.Timestamp(v, unit="D").strftime("%Y-%m-%d"))
                       for v in table.values(n)], dtype="object")
            if table.types[n] == "date" else table.df[n])
        for n in table.names()})
    text = out.to_csv(index=False, lineterminator="\n")
    return "(nl-dataframe-read-csv-string %s)" % lisp_string(text)


# ---------------------------------------------------------------- operations
# Each takes (rng, table, other) and returns (lisp form over f and g, result),
# or None when it does not apply.

def op_filter(rng, t, other):
    conditions = []
    mask = pd.Series(True, index=t.df.index)
    for _ in range(rng.choice([1, 1, 2])):
        name = rng.choice(t.names())
        kind = t.types[name]
        s = t.df[name]
        ops = ["=", "/=", "in", "not-in", "missing", "present"]
        if kind != "bool":
            ops += ["<", "<=", ">", ">=", "between"]
        if kind == "string":
            ops += ["contains", "starts-with"]
        op = rng.choice(ops)
        pick = [v for v in t.values(name) if v is not None] or [random_value(rng, kind)]
        a, b = rng.choice(pick), rng.choice(pick + [random_value(rng, kind)])
        present = s.notna()
        if op == "missing":
            m, args = s.isna(), []
        elif op == "present":
            m, args = present, []
        elif op in ("in", "not-in"):
            items = [rng.choice(pick) for _ in range(rng.randint(0, 3))]
            isin = pd.Series([v is not None and v in items for v in t.values(name)],
                             index=s.index, dtype=bool)
            m = isin if op == "in" else present & ~isin
            args = ["(" + " ".join(lisp(v) for v in items) + ")"]
        elif op == "contains":
            m = pd.Series([v is not None and a[:1] in v for v in t.values(name)],
                          index=s.index, dtype=bool)
            args = [lisp(a[:1])]
        elif op == "starts-with":
            m = pd.Series([v is not None and v.startswith(a[:1]) for v in t.values(name)],
                          index=s.index, dtype=bool)
            args = [lisp(a[:1])]
        elif op == "between":
            lo, hi = sorted([a, b])
            m = pd.Series([v is not None and lo <= v <= hi for v in t.values(name)],
                          index=s.index, dtype=bool)
            args = [lisp(lo), lisp(hi)]
        else:
            compare = {"=": s.eq, "/=": s.ne, "<": s.lt, "<=": s.le, ">": s.gt,
                       ">=": s.ge}[op]
            m = compare(a).fillna(False).astype(bool) & present
            args = [lisp(a)]
        conditions.append("'(%s %s %s)" % (lisp_string(name), op, " ".join(args)))
        mask &= m
    return ("(nl-dataframe-filter f %s)" % " ".join(conditions),
            Table(t.df[mask], t.types))


def op_sort(rng, t, other):
    keys = rng.sample(t.names(), rng.randint(1, min(3, len(t.names()))))
    ascending = [rng.random() < 0.6 for _ in keys]
    forms = [lisp_string(k) if a else "'(%s . desc)" % lisp_string(k)
             for k, a in zip(keys, ascending)]
    df = t.df.sort_values(keys, ascending=ascending, kind="stable",
                          na_position="last")
    return "(nl-dataframe-sort f %s)" % " ".join(forms), Table(df, t.types)


def op_select(rng, t, other):
    keys = rng.sample(t.names(), rng.randint(1, len(t.names())))
    return ("(nl-dataframe-select f %s)" % lisp_names(keys),
            Table(t.df[keys], {k: t.types[k] for k in keys}))


def op_rename(rng, t, other):
    old = rng.choice(t.names())
    new = old + "_r"
    if new in t.names():
        return None
    types = {new if n == old else n: t.types[n] for n in t.names()}
    return ("(nl-dataframe-rename f '((%s . %s)))" % (lisp_string(old), lisp_string(new)),
            Table(t.df.rename(columns={old: new}), types))


def op_rows(rng, t, other):
    n = rng.randint(-4, 8)
    which = rng.choice(["head", "tail", "slice", "take"])
    if which == "head":
        return "(nl-dataframe-head f %d)" % n, Table(t.df.head(n), t.types)
    if which == "tail":
        return "(nl-dataframe-tail f %d)" % n, Table(t.df.tail(n), t.types)
    if which == "slice":
        a, b = rng.randint(-10, 10), rng.randint(-10, 30)
        return "(nl-dataframe-slice f %d %d)" % (a, b), Table(t.df.iloc[a:b], t.types)
    size = len(t.df)
    if size == 0:
        return None
    at = [rng.randrange(-size, size) for _ in range(rng.randint(0, 6))]
    return ("(nl-dataframe-take f '(%s))" % " ".join(map(str, at)),
            Table(t.df.take(at), t.types))


def op_with(rng, t, other):
    numbers = t.of("int", "float")
    if not numbers or "w" in t.names():
        return None
    a, b = rng.choice(numbers), rng.choice(numbers)
    how = rng.choice(["sum", "scale", "greater"])
    if how == "sum":
        kind = "float" if "float" in (t.types[a], t.types[b]) else "int"
        form, result = "(lambda (x y) (+ x y))", t.df[a] + t.df[b]
        cols = [a, b]
    elif how == "scale":
        kind = t.types[a]
        form, result = "(lambda (x) (- (* x 3) 1))", t.df[a] * 3 - 1
        cols = [a]
    else:
        kind = "bool"
        form = "(lambda (x y) (if (> x y) t :false))"
        result = t.df[a] > t.df[b]
        cols = [a, b]
    df = t.df.copy()
    values = [None if pd.isna(x) else x for x in result]
    df["w"] = series(values, kind)
    types = dict(t.types, w=kind)
    # A column without any value has the type any.
    lisp_type = " :type '%s" % kind
    return ("(nl-dataframe-with f \"w\" %s %s%s)" % (lisp_names(cols), form, lisp_type),
            Table(df, types))


def group_ids(df, keys):
    return df.groupby(keys, sort=False, dropna=False).ngroup()


def op_group(rng, t, other):
    keys = rng.sample(t.names(), rng.randint(1, min(2, len(t.names()))))
    rest = [n for n in t.names() if n not in keys]
    if len(t.df) == 0 or "rows" in keys:
        return None
    gid = group_ids(t.df, keys)
    first = [int(i) for i in gid.drop_duplicates().index]
    data = {k: t.df[k].take(first).reset_index(drop=True) for k in keys}
    types = {k: t.types[k] for k in keys}
    specs = ['("rows" size)']
    data["rows"] = series(list(gid.groupby(gid, sort=False).size()), "int")
    types["rows"] = "int"
    for i in range(rng.randint(1, 3)):
        if not rest:
            break
        col = rng.choice(rest)
        kind = t.types[col]
        funcs = ["count", "nunique", "first", "last", "min", "max"]
        if kind in ("int", "float"):
            funcs += ["sum", "mean", "median", "std", "var", "quantile"]
        func = rng.choice(funcs)
        name = "v%d" % i
        if name in keys:
            return None
        grouped = t.df[col].groupby(gid, sort=False)
        out_kind = {"count": "int", "nunique": "int", "mean": "float",
                    "median": "float", "std": "float", "var": "float",
                    "quantile": "float"}.get(func, kind)
        extra = ""
        if func in ("min", "max", "first", "last"):
            values = []
            for _, part in grouped:
                part = part.dropna()
                if len(part) == 0:
                    values.append(None)
                elif func == "first":
                    values.append(part.iloc[0])
                elif func == "last":
                    values.append(part.iloc[-1])
                else:
                    values.append(getattr(part, func)())
        elif func == "quantile":
            q = rng.choice([0, 0.1, 0.25, 0.5, 0.9, 1])
            extra = " %s" % q
            values = [None if part.dropna().empty
                      else float(part.dropna().astype("float64").quantile(q))
                      for _, part in grouped]
        else:
            values = list(getattr(grouped, func)())
        values = [None if v is None or pd.isna(v) else v for v in values]
        data[name] = series(values, out_kind)
        types[name] = out_kind
        specs.append("(%s %s %s%s)" % (lisp_string(name), func, lisp_string(col), extra))
    return ("(nl-dataframe-group-by f %s '(%s))" % (lisp_names(keys), " ".join(specs)),
            Table(pd.DataFrame(data), types))


def op_group_with(rng, t, other):
    numbers = t.of("int", "float")
    if not numbers or "gw" in t.names() or len(t.df) == 0:
        return None
    col = rng.choice(numbers)
    keys = rng.sample(t.names(), 1)
    gid = group_ids(t.df, keys)
    grouped = t.df[col].groupby(gid, sort=False)
    func = rng.choice(["cumsum", "share", "sum", "rank", "cumcount"])
    kind, extra = t.types[col], ""
    if func == "cumsum":
        result = grouped.cumsum()
    elif func == "sum":
        result = grouped.transform("sum")
    elif func == "cumcount":
        result, kind = grouped.cumcount(), "int"
    elif func == "share":
        total = grouped.transform("sum")
        kind = "float"
        result = [None if pd.isna(v) or pd.isna(s) or s == 0 else float(v) / float(s)
                  for v, s in zip(t.df[col], total)]
    else:
        method = rng.choice(["average", "min", "max", "first", "dense"])
        desc = rng.random() < 0.3
        extra = " %s%s" % (method, " desc" if desc else "")
        kind = "float" if method == "average" else "int"
        result = grouped.rank(method=method, ascending=not desc)
    values = [None if pd.isna(x) else (float(x) if kind == "float" else int(x))
              for x in result]
    df = t.df.copy()
    df["gw"] = series(values, kind)
    return ("(nl-dataframe-group-with f %s '((\"gw\" %s %s%s)))"
            % (lisp_names(keys), func, lisp_string(col), extra),
            Table(df, dict(t.types, gw=kind)))


def op_value_counts(rng, t, other):
    keys = rng.sample(t.names(), rng.randint(1, min(2, len(t.names()))))
    if len(t.df) == 0 or "count" in keys:
        return None
    gid = group_ids(t.df, keys)
    first = [int(i) for i in gid.drop_duplicates().index]
    df = pd.DataFrame({k: t.df[k].take(first).reset_index(drop=True) for k in keys})
    df["count"] = series(list(gid.groupby(gid, sort=False).size()), "int")
    df = df.sort_values("count", ascending=False, kind="stable")
    return ("(nl-dataframe-value-counts f %s)" % lisp_names(keys),
            Table(df, dict({k: t.types[k] for k in keys}, count="int")))


def op_distinct(rng, t, other):
    keys = rng.sample(t.names(), rng.randint(1, len(t.names())))
    return ("(nl-dataframe-distinct f %s)" % lisp_names(keys),
            Table(t.df.drop_duplicates(subset=keys), t.types))


def op_join(rng, t, other):
    shared = [n for n in t.names() if n in other.names() and t.types[n] == other.types[n]]
    if not shared:
        return None
    keys = rng.sample(shared, rng.randint(1, min(2, len(shared))))
    how = rng.choice(["inner", "left", "right", "outer", "semi", "anti"])
    left = t.df.copy()
    right = other.df.copy()
    lnames, rnames = list(left.columns), list(right.columns)
    final = list(lnames)
    types = dict(t.types)
    if how not in ("semi", "anti"):
        clash = [n for n in rnames if n not in keys and n in lnames]
        final = [n + "_x" if n in clash else n for n in lnames]
        types = {n + "_x" if n in clash else n: t.types[n] for n in lnames}
        for n in rnames:
            if n not in keys:
                new = n + "_y" if n in clash else n
                final.append(new)
                types[new] = other.types[n]
        if len(set(final)) != len(final):
            return None
        left = left.rename(columns={n: n + "_x" for n in clash})
        right = right.rename(columns={n: n + "_y" for n in clash})
    left["_l"] = series(range(len(left)), "int")
    right["_r"] = series(range(len(right)), "int")
    lkeyed = left.dropna(subset=keys)
    rkeyed = right.dropna(subset=keys)
    pairs = lkeyed[keys + ["_l"]].merge(rkeyed[keys + ["_r"]], on=keys, how="inner")
    lrow, rrow = list(pairs["_l"]), list(pairs["_r"])
    if how in ("semi", "anti"):
        found = set(lrow)
        keep = [i for i in range(len(left)) if (i in found) == (how == "semi")]
        return ("(nl-dataframe-join f g %s :how '%s)" % (lisp_names(keys), how),
                Table(t.df.take(keep), t.types))
    rows = sorted(zip(lrow, rrow))
    if how in ("left", "outer"):
        have = set(lrow)
        rows += [(i, -1) for i in range(len(left)) if i not in have]
        rows.sort()
    if how in ("right", "outer"):
        have = set(rrow)
        rows += [(-1, j) for j in range(len(right)) if j not in have]
    data = {}
    for name in final:
        if name in keys:
            values = [t.values(name)[i] if i >= 0 else other.values(name)[j]
                      for i, j in rows]
        elif name in left.columns:
            column = Table(left[[name]], {name: types[name]}).values(name)
            values = [column[i] if i >= 0 else None for i, _ in rows]
        else:
            column = Table(right[[name]], {name: types[name]}).values(name)
            values = [column[j] if j >= 0 else None for _, j in rows]
        data[name] = series(values, types[name])
    return ("(nl-dataframe-join f g %s :how '%s)" % (lisp_names(keys), how),
            Table(pd.DataFrame(data, index=range(len(rows))), types))


def op_concat(rng, t, other):
    types = dict(t.types)
    for n in other.names():
        if n not in types:
            types[n] = other.types[n]
        elif types[n] != other.types[n]:
            return None
    names = t.names() + [n for n in other.names() if n not in t.names()]
    data = {}
    for n in names:
        values = []
        for table in (t, other):
            values += table.values(n) if n in table.names() else [None] * len(table.df)
        data[n] = series(values, types[n])
    size = len(t.df) + len(other.df)
    return ("(nl-dataframe-concat (list f g))",
            Table(pd.DataFrame(data, index=range(size)), types))


def op_drop_missing(rng, t, other):
    cols = rng.sample(t.names(), rng.randint(1, len(t.names())))
    how = rng.choice(["any", "all"])
    return ("(nl-dataframe-drop-missing f :columns %s :how '%s)" % (lisp_names(cols), how),
            Table(t.df.dropna(subset=cols, how=how), t.types))


def op_fill_missing(rng, t, other):
    cols = rng.sample(t.names(), 1)
    name = cols[0]
    method = rng.choice(["forward", "backward", "value"])
    df = t.df.copy()
    if method == "value":
        value = random_value(rng, t.types[name])
        if value is False:
            value = True
        df[name] = df[name].fillna(value)
        arg = ":value %s" % lisp(value)
    else:
        df[name] = df[name].ffill() if method == "forward" else df[name].bfill()
        arg = ":method '%s" % method
    return ("(nl-dataframe-fill-missing f %s :columns %s)" % (arg, lisp_names(cols)),
            Table(df, t.types))


def op_convert(rng, t, other):
    name = rng.choice(t.names())
    kind = t.types[name]
    df = t.df.copy()
    if kind == "int":
        to = rng.choice(["float", "string"])
        values = [None if v is None else (float(v) if to == "float" else str(v))
                  for v in t.values(name)]
    elif kind == "float":
        # The text of a float must read back equal.
        return ("(nl-dataframe-convert (nl-dataframe-convert f '((%s . string)))"
                " '((%s . float)))" % (lisp_string(name), lisp_string(name)),
                Table(df, t.types))
    elif kind == "date":
        to = "string"
        values = [None if v is None else pd.Timestamp(v, unit="D").strftime("%Y-%m-%d")
                  for v in t.values(name)]
    else:
        return None
    df[name] = series(values, to)
    return ("(nl-dataframe-convert f '((%s . %s)))" % (lisp_string(name), to),
            Table(df, dict(t.types, **{name: to})))


def op_csv(rng, t, other):
    types = lisp_list(["(%s . %s)" % (lisp_string(n), t.types[n]) for n in t.names()])
    sep = rng.choice(["?,", "?\\t", "?;"])
    return ("(nl-dataframe-read-csv-string (nl-dataframe-csv-string f :separator %s)"
            " :separator %s :types '%s)" % (sep, sep, types),
            Table(t.df, t.types))


def op_describe(rng, t, other):
    numbers = t.of("int", "float")
    if not numbers:
        return None
    labels = ["count", "mean", "std", "min", "25%", "50%", "75%", "max"]
    data = {"stat": series(labels, "string")}
    types = {"stat": "string"}
    for n in numbers:
        described = t.df[n].dropna().astype("float64").describe()
        data[n] = series([None if pd.isna(described[s]) else float(described[s])
                          for s in labels], "float")
        types[n] = "float"
    if "stat" in numbers:
        return None
    return "(nl-dataframe-describe f)", Table(pd.DataFrame(data), types)


OPS = [op_filter, op_filter, op_sort, op_sort, op_select, op_rename, op_rows,
       op_with, op_group, op_group, op_group_with, op_value_counts, op_distinct,
       op_join, op_join, op_concat, op_drop_missing, op_fill_missing, op_convert,
       op_csv]


# ---------------------------------------------------------------- second part
# Each of these ends a chain: (rng, table) -> (list of lisp forms, result).

def table_of(columns):
    """A Table of (name, kind, values); NaN stays apart from missing."""
    data, types = {}, {}
    for name, kind, values in columns:
        nan = any(isinstance(v, float) and math.isnan(v) for v in values)
        data[name] = pd.Series(values, dtype="object") if nan else series(values, kind)
        types[name] = kind
    return Table(pd.DataFrame(data), types)


def columns_of(t):
    return [(n, t.types[n], t.values(n)) for n in t.names()]


def with_column(t, name, kind, values):
    out = [c for c in columns_of(t) if c[0] != name]
    return table_of(out + [(name, kind, values)])


def day(n):
    return EPOCH + datetime.timedelta(days=n)


def number(date):
    return (date - EPOCH).days


def moved(date, months):
    total = date.year * 12 + date.month - 1 + months
    year, month = divmod(total, 12)
    month += 1
    return datetime.date(year, month, min(date.day, calendar.monthrange(year, month)[1]))


def rows_by(t, key):
    """The row positions of each group of the column KEY (None: all)."""
    if key is None:
        return [list(range(len(t.df)))]
    groups = {}
    for i, v in enumerate(t.values(key)):
        groups.setdefault(v, []).append(i)
    return list(groups.values())


def by_key(rng, t):
    return rng.choice([None, None] + t.of("string", "int", "bool"))


def by_form(key):
    return "" if key is None else " :by %s" % lisp_string(key)


def end_part(rng, t):
    dates = t.of("date")
    if not dates:
        return None
    col = rng.choice(dates)
    first = rng.randint(1, 12)
    part = rng.choice(["year", "month", "day", "weekday", "yearday", "week", "iso-year",
                       "quarter", "fiscal-year", "fiscal-quarter", "fiscal-month",
                       "days-in-month", "month-end"])

    def get(n):
        d = day(n)
        if part in ("year", "month", "day"):
            return getattr(d, part)
        if part == "weekday":
            return d.weekday()
        if part == "yearday":
            return d.timetuple().tm_yday
        if part == "week":
            return d.isocalendar()[1]
        if part == "iso-year":
            return d.isocalendar()[0]
        if part == "quarter":
            return (d.month - 1) // 3 + 1
        if part == "fiscal-year":
            return d.year if d.month >= first else d.year - 1
        if part == "fiscal-quarter":
            return (d.month - first) % 12 // 3 + 1
        if part == "fiscal-month":
            return (d.month - first) % 12 + 1
        if part == "days-in-month":
            return calendar.monthrange(d.year, d.month)[1]
        return d.day == calendar.monthrange(d.year, d.month)[1]

    values = [None if v is None else get(v) for v in t.values(col)]
    kind = "bool" if part == "month-end" else "int"
    return (["(nl-dataframe-with-part f \"z\" %s '%s :first-month %d)"
             % (lisp_string(col), part, first)], with_column(t, "z", kind, values))


def end_period(rng, t):
    dates = t.of("date")
    if not dates:
        return None
    col = rng.choice(dates)
    first = rng.randint(1, 12)
    unit, freq = rng.choice([("year", "Y"), ("quarter", "Q"), ("month", "M"),
                             ("week", "W-SUN"), ("day", "D"),
                             ("fiscal-year", "Y-" + calendar.month_abbr[(first + 10) % 12 + 1].upper())])
    present = [v for v in t.values(col) if v is not None]
    starts = iter(pd.to_datetime(present, unit="D").to_period(freq).start_time)
    values = [None if v is None else number(next(starts).date()) for v in t.values(col)]
    return (["(nl-dataframe-with-period f \"z\" %s '%s :first-month %d)"
             % (lisp_string(col), unit, first)], with_column(t, "z", "date", values))


def end_months(rng, t):
    dates = t.of("date")
    if not dates:
        return None
    col = rng.choice(dates)
    n = rng.randint(-30, 30)
    values = []
    for v in t.values(col):
        values.append(None if v is None
                      else number((pd.Timestamp(day(v)) + pd.DateOffset(months=n)).date()))
    return (["(nl-dataframe-with-months f \"z\" %s %d)" % (lisp_string(col), n)],
            with_column(t, "z", "date", values))


def end_resample(rng, t):
    dates, numbers = t.of("date"), t.of("int", "float")
    if not dates or not numbers:
        return None
    col, num = rng.choice(dates), rng.choice(numbers)
    unit, freq = rng.choice([("month", "MS"), ("quarter", "QS"), ("week", "W-MON"),
                             ("year", "YS"), ("day", "D")])
    pairs = [(d, v) for d, v in zip(t.values(col), t.values(num)) if d is not None]
    if pairs and unit == "day" and max(p[0] for p in pairs) - min(p[0] for p in pairs) > 800:
        unit, freq = "month", "MS"
    agg = [("total", t.types[num], []), ("rows", "int", [])]
    keys = []
    if pairs:
        frame = pd.DataFrame(
            {"v": series([p[1] for p in pairs], t.types[num]).array},
            index=pd.to_datetime([p[0] for p in pairs], unit="D"))
        grouped = frame.resample(freq, label="left", closed="left")["v"]
        sums, sizes = grouped.sum(), grouped.size()
        keys = [number(i.date()) for i in sums.index]
        agg = [("total", t.types[num], [x.item() if hasattr(x, "item") else x for x in sums]),
               ("rows", "int", [int(x) for x in sizes])]
    return (["(nl-dataframe-resample f %s '%s '((\"total\" sum %s) (\"rows\" size)))"
             % (lisp_string(col), unit, lisp_string(num))],
            table_of([(col, "date", keys)] + agg))


def end_shift(rng, t):
    col = rng.choice(t.names())
    n = rng.randint(-3, 3)
    key = by_key(rng, t)
    values = t.values(col)
    out = [None] * len(values)
    for rows in rows_by(t, key):
        part = series([values[i] for i in rows], t.types[col]).shift(n)
        for i, v in zip(rows, Table(part.to_frame("v"), {}).values("v")):
            out[i] = v
    return (["(nl-dataframe-shift f \"z\" %s %d%s)" % (lisp_string(col), n, by_form(key))],
            with_column(t, "z", t.types[col], out))


def end_change(rng, t):
    numbers = t.of("int", "float", "date")
    if not numbers:
        return None
    col = rng.choice(numbers)
    what = rng.choice(["diff", "pct-change"])
    if what == "pct-change" and t.types[col] == "date":
        what = "diff"
    n = rng.choice([1, 1, 2, -1])
    key = by_key(rng, t)
    values = t.values(col)
    out = [None] * len(values)
    for rows in rows_by(t, key):
        part = pd.Series([float("nan") if values[i] is None else values[i] for i in rows],
                         dtype="float64")
        if what == "diff":
            done = [None] * len(rows)
            for k in range(len(rows)):
                if 0 <= k - n < len(rows) and values[rows[k]] is not None \
                        and values[rows[k - n]] is not None:
                    done[k] = values[rows[k]] - values[rows[k - n]]
        else:
            ratio = part.pct_change(n, fill_method=None)
            before = part.shift(n)
            done = [None if pd.isna(a) or pd.isna(b) else float(r)
                    for a, b, r in zip(part, before, ratio)]
        for i, v in zip(rows, done):
            out[i] = v
    kind = "float" if what == "pct-change" or t.types[col] == "float" else "int"
    return (["(nl-dataframe-%s f \"z\" %s %d%s)" % (what, lisp_string(col), n, by_form(key))],
            with_column(t, "z", kind, out))


def end_cumulate(rng, t):
    numbers = t.of("int", "float")
    if not numbers:
        return None
    col = rng.choice(numbers)
    what = rng.choice(["cumsum", "cumprod", "cummin", "cummax"])
    key = by_key(rng, t)
    values = t.values(col)
    out = [None] * len(values)
    for rows in rows_by(t, key):
        acc = None
        for i in rows:
            v = values[i]
            if v is None:
                continue
            if acc is None:
                acc = v
            elif what == "cumsum":
                acc = math.fsum([values[j] for j in rows[:rows.index(i) + 1]
                                 if values[j] is not None]) if t.types[col] == "float" else acc + v
            elif what == "cumprod":
                acc = acc * v
            else:
                acc = min(acc, v) if what == "cummin" else max(acc, v)
            out[i] = acc
    # pandas holds int64; here ints are exact at any size.
    if any(v is not None and abs(v) > 2**62 for v in out):
        return None
    if what == "cumprod" and len(values) > 12:
        return None
    return (["(nl-dataframe-%s f \"z\" %s%s)" % (what, lisp_string(col), by_form(key))],
            with_column(t, "z", t.types[col], out))


def end_rank(rng, t):
    col = rng.choice(t.names())
    method = rng.choice(["average", "min", "max", "first", "dense"])
    desc, pct = rng.random() < 0.4, rng.random() < 0.3
    key = by_key(rng, t)
    values = t.values(col)
    out = [None] * len(values)
    for rows in rows_by(t, key):
        part = pd.Series([values[i] for i in rows], dtype="object")
        if t.types[col] != "string":
            part = pd.Series([float("nan") if values[i] is None else float(values[i])
                              for i in rows], dtype="float64")
        ranks = part.rank(method=method, ascending=not desc, pct=pct)
        for i, r in zip(rows, ranks):
            out[i] = None if pd.isna(r) else (float(r) if pct or method == "average" else int(r))
    kind = "float" if pct or method == "average" else "int"
    return (["(nl-dataframe-rank f \"z\" %s :method '%s%s%s%s)"
             % (lisp_string(col), method, " :desc t" if desc else "",
                " :pct t" if pct else "", by_form(key))], with_column(t, "z", kind, out))


def end_window(rng, t):
    numbers = t.of("int", "float")
    if not numbers:
        return None
    col = rng.choice(numbers)
    what = rng.choice(["sum", "mean", "min", "max", "count", "var", "std", "median"])
    window = rng.choice([None, 1, 2, 3, 5, 9])
    least = rng.randint(0, window) if window else rng.randint(0, 3)
    center = window is not None and rng.random() < 0.3
    key = by_key(rng, t)
    values = t.values(col)
    out = [None] * len(values)
    for rows in rows_by(t, key):
        part = pd.Series([float("nan") if values[i] is None else float(values[i]) for i in rows],
                         dtype="float64")
        roller = (part.rolling(window, min_periods=least, center=center) if window
                  else part.expanding(min_periods=least))
        from_pandas = getattr(roller, what)() if what in ("min", "max", "median") else None
        for k, i in enumerate(rows):
            offset = (window - 1) // 2 if center else 0
            end = k + 1 + offset
            start = max(0, end - window) if window else 0
            here = [float(values[j]) for j in rows[start:max(0, end)] if values[j] is not None]
            if len(here) < least:
                value = None
            elif what == "count":
                value = len(here)
            elif what == "sum":
                value = math.fsum(here)
            elif what == "mean":
                value = math.fsum(here) / len(here) if here else None
            elif what in ("var", "std"):
                value = None
                if len(here) > 1:
                    exact = [fractions.Fraction(x) for x in here]
                    mean = sum(exact) / len(exact)
                    value = float(sum((x - mean) ** 2 for x in exact) / (len(exact) - 1))
                    if what == "std":
                        value = math.sqrt(value)
            else:
                value = None if pd.isna(from_pandas.iloc[k]) else float(from_pandas.iloc[k])
                if value is not None and what != "median" and t.types[col] == "int":
                    value = int(value)
            out[i] = value
    kind = ("int" if what == "count" or (what in ("min", "max") and t.types[col] == "int")
            else "float")
    if window:
        form = "(nl-dataframe-rolling f \"z\" %s %d '%s :min-periods %d%s%s)" % (
            lisp_string(col), window, what, least, " :center t" if center else "", by_form(key))
    else:
        form = "(nl-dataframe-expanding f \"z\" %s '%s :min-periods %d%s)" % (
            lisp_string(col), what, least, by_form(key))
    return ([form], with_column(t, "z", kind, out))


def label(value, kind):
    if kind == "date":
        return day(value).isoformat()
    if kind == "bool":
        return "true" if value else "false"
    return str(value)


def present_rows(t, names):
    keep = [i for i in range(len(t.df)) if all(t.values(n)[i] is not None for n in names)]
    form = "(nl-dataframe-filter f %s)" % " ".join("'(%s present)" % lisp_string(n)
                                                   for n in names)
    return form, Table(t.df.iloc[keep], t.types)


def free_name(name, taken):
    out, k = name, 2
    while out in taken:
        out, k = "%s_%d" % (name, k), k + 1
    taken.add(out)
    return out


def end_pivot(rng, t):
    strings, numbers = t.of("string"), t.of("int", "float")
    others = t.of("string", "int", "bool", "date")
    if not strings or not numbers:
        return None
    row = rng.choice(strings)
    rest = [n for n in others if n != row]
    if not rest:
        return None
    col = rng.choice(rest)
    num = rng.choice([n for n in numbers if n != col] or numbers)
    if num == col:
        return None
    func = rng.choice(["sum", "count", "max"])
    totals = rng.random() < 0.5
    form, t = present_rows(t, [row, col])
    if len(t.df) == 0:
        return None
    values = t.values(num)
    keys = list(zip(t.values(row), t.values(col)))
    rows, cols = sorted({k[0] for k in keys}), sorted({k[1] for k in keys})

    def agg(match):
        picked = [v for k, v in zip(keys, values) if match(k)]
        if not picked:
            return None
        here = [v for v in picked if v is not None]
        if func == "count":
            return len(here)
        if func == "sum":
            return math.fsum(here) if t.types[num] == "float" else sum(here)
        return max(here) if here else None

    kind = "int" if func == "count" else t.types[num]
    taken = {row}
    head = rows + (["Total"] if totals else [])
    out = [(row, "string", head)]
    for c in cols:
        cells = [agg(lambda k: k == (r, c)) for r in rows]
        if totals:
            cells.append(agg(lambda k: k[1] == c))
        out.append((free_name(label(c, t.types[col]) or "(empty)", taken), kind, cells))
    if totals:
        out.append((free_name("Total", taken), kind,
                    [agg(lambda k: k[0] == r) for r in rows] + [agg(lambda k: True)]))
    return ([form, "(nl-dataframe-pivot f %s %s '(\"v\" %s %s)%s)"
             % (lisp_string(row), lisp_string(col), func, lisp_string(num),
                " :totals t" if totals else "")], table_of(out))


def end_crosstab(rng, t):
    strings = t.of("string")
    if len(t.names()) < 2 or not strings:
        return None
    row = rng.choice(strings)
    rest = [n for n in t.of("string", "int") if n != row]
    if not rest:
        return None
    col = rng.choice(rest)
    normalize = rng.choice([None, None, "all", "rows", "columns"])
    form, t = present_rows(t, [row, col])
    if len(t.df) == 0:
        return None
    pd_norm = {None: False, "all": "all", "rows": "index", "columns": "columns"}[normalize]
    done = pd.crosstab(pd.Series(t.values(row), dtype="object"),
                       pd.Series(t.values(col), dtype="object"), normalize=pd_norm)
    taken = {row}
    out = [(row, "string", list(done.index))]
    for c in done.columns:
        out.append((free_name(label(c, t.types[col]) or "(empty)", taken),
                    "float" if normalize else "int",
                    [float(x) if normalize else int(x) for x in done[c]]))
    extra = " :normalize '%s" % normalize if normalize else ""
    return ([form, "(nl-dataframe-crosstab f %s %s%s)"
             % (lisp_string(row), lisp_string(col), extra)], table_of(out))


def end_melt(rng, t):
    numbers = t.of("int", "float")
    if not numbers or {"variable", "value"} & set(t.names()):
        return None
    melted = rng.sample(numbers, rng.randint(1, len(numbers)))
    ids = [n for n in t.names() if n not in melted and rng.random() < 0.6]
    done = t.df[ids + melted].melt(id_vars=ids, value_vars=melted)
    kind = "float" if any(t.types[n] == "float" for n in melted) else "int"
    rows = len(t.df)
    if rows == 0 or all(v is None for n in melted for v in t.values(n)):
        return None
    if kind == "float" and all(v is None for n in melted if t.types[n] == "float"
                               for v in t.values(n)):
        return None
    if kind == "int":
        kind = "int"
    out = [(n, t.types[n], Table(done, {}).values(n)) for n in ids]
    out.append(("variable", "string", list(done["variable"])))
    out.append(("value", kind, [None if pd.isna(v) else (float(v) if kind == "float" else int(v))
                                for v in done["value"]]))
    return (["(nl-dataframe-melt f :ids %s :columns %s)" % (lisp_names(ids), lisp_names(melted))],
            table_of(out))


def end_cut(rng, t):
    numbers = t.of("int", "float")
    if not numbers:
        return None
    col = rng.choice(numbers)
    values = t.values(col)
    present = [v for v in values if v is not None]
    if not present:
        return None
    x = pd.Series([float("nan") if v is None else float(v) for v in values], dtype="float64")
    how = rng.choice(["bins", "edges", "quantiles"])
    right = rng.random() < 0.7
    if how == "quantiles":
        q = rng.randint(1, 5)
        try:
            codes = pd.qcut(x, q, labels=False, duplicates="drop")
        except (ValueError, IndexError):
            return None
        if len(set(present)) < 2:
            return None
        form = "(nl-dataframe-qcut f \"z\" %s %d :labels 'codes :duplicates 'drop)" % (
            lisp_string(col), q)
    else:
        if how == "bins":
            bins = rng.randint(1, 6)
            spec = str(bins)
        else:
            bins = sorted(set(rng.choice(present + [-1000, 0, 1000]) for _ in range(4)))
            if len(bins) < 2:
                return None
            spec = "'(" + " ".join(lisp(v) for v in bins) + ")"
        lowest = how == "edges" and rng.random() < 0.5
        codes = pd.cut(x, bins, labels=False, right=right, include_lowest=lowest)
        form = "(nl-dataframe-cut f \"z\" %s %s :labels 'codes :right %s%s)" % (
            lisp_string(col), spec, "t" if right else "nil",
            " :include-lowest t" if lowest else "")
    return ([form], with_column(t, "z", "int",
                                [None if pd.isna(c) else int(c) for c in codes]))


def end_dummies(rng, t):
    names = t.of("string", "int")
    if not names:
        return None
    col = rng.choice(names)
    drop = rng.random() < 0.3
    values = t.values(col)
    levels = sorted({v for v in values if v is not None})
    if len(levels) > 12:
        return None
    taken = {n for n in t.names() if n != col}
    out = []
    for name, kind, column in columns_of(t):
        if name != col:
            out.append((name, kind, column))
            continue
        for level in levels[1 if drop else 0:]:
            out.append((free_name("%s_%s" % (col, level), taken), "bool",
                        [v == level for v in values]))
    if not out:
        return None
    return (["(nl-dataframe-dummies f %s%s)" % (lisp_string(col), " :drop-first t" if drop else "")],
            table_of(out))


def moments(pairs):
    """n, sxx, syy, sxy of the pairs, exactly."""
    n = len(pairs)
    if not n:
        return 0, 0, 0, 0
    xs = [fractions.Fraction(p[0]) for p in pairs]
    ys = [fractions.Fraction(p[1]) for p in pairs]
    mx, my = sum(xs) / n, sum(ys) / n
    return (n, sum((x - mx) ** 2 for x in xs), sum((y - my) ** 2 for y in ys),
            sum((x - mx) * (y - my) for x, y in zip(xs, ys)))


def end_corr(rng, t):
    # Compared with exact fractions: pandas rounds on large values.
    numbers = t.of("int", "float", "bool")
    if not numbers or "column" in t.names():
        return None
    what = rng.choice(["corr", "cov"])
    # A sum of products cancels away among values like 2**40.
    if any(v is not None and abs(v) > 10**9 for n in numbers for v in t.values(n)):
        return None
    columns = {n: [None if v is None else float(v) for v in t.values(n)] for n in numbers}
    out = [("column", "string", numbers)]
    for a in numbers:
        cells = []
        for b in numbers:
            n, sxx, syy, sxy = moments([(x, y) for x, y in zip(columns[a], columns[b])
                                        if x is not None and y is not None])
            if what == "cov":
                cells.append(float(sxy / (n - 1)) if n > 1 else None)
            elif n > 1 and sxx and syy:
                cells.append(float(sxy) / math.sqrt(float(sxx * syy)))
            else:
                cells.append(None)
        out.append((a, "float", cells))
    return (["(nl-dataframe-%s f)" % what], table_of(out))


def types_form(t):
    return lisp_list(["(%s . %s)" % (lisp_string(n), t.types[n]) for n in t.names()])


def plain_frame(t):
    """A pandas frame with Python objects, dates as dates."""
    return pd.DataFrame({
        n: pd.Series([None if v is None else (day(v) if t.types[n] == "date" else v)
                      for v in t.values(n)], dtype="object")
        for n in t.names()}, index=range(len(t.df)))


def end_json(rng, t):
    if not t.names():
        return None
    fmt = rng.choice(["records", "columns", "lines"])
    if len(t.df) == 0:
        fmt = "columns"
    if rng.random() < 0.5:
        text = "(nl-dataframe-json-string f :format '%s)" % fmt
    else:
        frame = plain_frame(t)
        for n in t.of("date"):
            frame[n] = pd.Series([None if v is None else v.isoformat() for v in frame[n]],
                                 dtype="object")
        records = frame.to_dict("records")
        if fmt == "columns":
            text = json.dumps({n: list(frame[n]) for n in frame.columns}, ensure_ascii=False)
        elif fmt == "lines":
            text = "".join(json.dumps(r) + "\n" for r in records)
        else:
            text = frame.to_json(orient="records", force_ascii=False, double_precision=15)
            # pandas keeps 15 digits only; json keeps every float.
            if t.of("float"):
                text = json.dumps(records, ensure_ascii=False)
        text = lisp_string(text)
    return (["(nl-dataframe-read-json-string %s :format '%s :types '%s)"
             % (text, fmt, types_form(t))], t)


def end_org(rng, t):
    for n in t.of("string"):
        if any(v is not None and (v == "" or v != v.strip() or "\n" in v or "\\" in v)
               for v in t.values(n)):
            return None
    if not t.names() or any(n != n.strip() for n in t.names()):
        return None
    return (["(nl-dataframe-from-org (nl-dataframe-to-org f) :types '%s)" % types_form(t)], t)


def end_xlsx(rng, t):
    if not t.names():
        return None
    file = os.path.join(WORK[0], "%d.xlsx" % rng.randrange(10**12))
    values = {n: [None if v == "" else v for v in t.values(n)] for n in t.names()}
    rows = len(t.df)
    while rows and all(values[n][rows - 1] is None for n in values):
        rows -= 1
    result = table_of([(n, t.types[n], values[n][:rows]) for n in t.names()])
    read = "(nl-dataframe-read-xlsx %s :types '%s :warn nil)" % (lisp_string(file),
                                                               types_form(t))
    if rng.random() < 0.5:
        # pandas writes the book.
        plain_frame(t).to_excel(file, index=False)
        return ([read], result)
    return (["(progn (nl-dataframe-write-xlsx f %s) %s)" % (lisp_string(file), read)], result)


ENDS = [end_part, end_period, end_months, end_resample, end_shift, end_change,
        end_cumulate, end_rank, end_window, end_window, end_pivot, end_pivot,
        end_crosstab, end_melt, end_cut, end_dummies, end_corr, end_json, end_org,
        end_xlsx]


def make_case(rng, number):
    kinds = ["int", "float", "string", "bool", "date"]
    pool = [("n", "int"), ("x", "float"), ("s", "string"), ("b", "bool"),
            ("d", "date"), ("顧客 名", "string"), ("k", "int")]
    mine = rng.sample(pool, rng.randint(2, 5))
    rows = rng.choice([0, 1, 2, 5, 12, 30, 80])
    table = random_table(rng, mine, rows)
    theirs = rng.sample(mine, rng.randint(1, len(mine)))
    theirs += [p for p in [("y", rng.choice(kinds))] if rng.random() < 0.6]
    other = random_table(rng, theirs, rng.choice([0, 1, 4, 10, 25]))
    start = make_form(table)
    if rows and rng.random() < 0.2:
        start = csv_form(table) or start
    steps = ["(f %s)" % start, "(g %s)" % make_form(other)]
    used = []
    current = table
    for _ in range(rng.randint(1, 4)):
        op = rng.choice(OPS)
        done = op(rng, current, other)
        if done is None:
            continue
        form, current = done
        steps.append("(f %s)" % form)
        used.append(op.__name__[3:])
        if not current.names():
            break
    ended = False
    if current.names() and rng.random() < 0.8:
        for op in rng.sample(ENDS, len(ENDS)):
            done = op(rng, current)
            if done is not None:
                forms, current = done
                steps.extend("(f %s)" % form for form in forms)
                used.append(op.__name__[4:])
                ended = True
                break
    if not ended and rng.random() < 0.4:
        done = op_describe(rng, current, other)
        if done:
            steps.append("(f %s)" % done[0])
            current = done[1]
            used.append("describe")
    code = "(chk-run %d (lambda () (let* (%s) (ignore g) f)))\n" % (number, "\n ".join(steps))
    return code, current, used


# ---------------------------------------------------------------- comparing

def expected(table):
    out = []
    for name in table.names():
        kind = table.types[name]
        out.append([name, kind, table.values(name)])
    return out


def same_value(a, b, kind):
    if a is None or b is None:
        return a is None and b is None
    if kind == "float":
        return isinstance(b, float) and (math.isclose(a, b, rel_tol=1e-9, abs_tol=1e-9)
                                         or (math.isnan(a) and math.isnan(b)))
    return type(a) is type(b) and a == b


def difference(want, got):
    if isinstance(got, dict):
        return "error: " + got["error"]
    if [c[0] for c in want] != [c[0] for c in got]:
        return "names %r, pandas %r" % ([c[0] for c in got], [c[0] for c in want])
    for (name, kind, values), (_, got_kind, got_values) in zip(want, got):
        if len(values) != len(got_values):
            return "column %r: %d rows, pandas %d" % (name, len(got_values), len(values))
        if kind != got_kind:
            return "column %r: type %s, expected %s" % (name, got_kind, kind)
        for i, (a, b) in enumerate(zip(values, got_values)):
            if not same_value(a, b, kind):
                return "column %r row %d: %r, pandas %r" % (name, i, b, a)
    return None


def tamper(got):
    """Change one value of a result, which the comparison must notice."""
    if isinstance(got, list):
        for column in got:
            if column[2]:
                column[2][0] = 12345.5 if column[2][0] is None else None
                return True
    return False


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--cases", type=int, default=600)
    parser.add_argument("--seed", type=int)
    parser.add_argument("--impl", choices=["nelisp", "emacs", "both"], default="both")
    parser.add_argument("--tamper", action="store_true")
    parser.add_argument("--keep", action="store_true")
    args = parser.parse_args()
    seed = args.seed if args.seed is not None else random.randrange(10**6)
    print("seed %d, %d cases, pandas %s" % (seed, args.cases, pd.__version__))
    rng = random.Random(seed)
    work = WORK[0] = tempfile.mkdtemp(prefix="dataframe-check-")
    cases = [make_case(rng, i) for i in range(args.cases)]
    counts = {}
    for _, _, used in cases:
        for name in used:
            counts[name] = counts.get(name, 0) + 1
    sizes = [len(table.df) for _, table, _ in cases]
    print("operations: %s" % " ".join("%s=%d" % kv for kv in sorted(counts.items())))
    print("results: %d with rows, %d rows in all"
          % (sum(1 for n in sizes if n), sum(sizes)))
    script = os.path.join(work, "cases.el")
    with open(script, "w", encoding="utf-8") as out:
        out.write(RUNNER)
        for code, _, _ in cases:
            out.write(code)
    path = []
    for package in ("nl-dataframe", "nl-xlsx", "nl-zip"):
        path += ["-L", os.path.join(ROOT, "packages", package, "src")]
    impls = ["nelisp", "emacs"] if args.impl == "both" else [args.impl]
    status = 0
    for impl in impls:
        program = os.environ.get(impl.upper(), impl)
        run = subprocess.run([program, "-Q", "--batch", *path, "-l", script],
                             capture_output=True, timeout=1800)
        results = {}
        for line in run.stdout.decode("utf-8", "replace").split("\n"):
            number, tab, text = line.partition("\t")
            if tab and number.isdigit():
                results[int(number)] = json.loads(text)
        failures = []
        for i, (code, table, used) in enumerate(cases):
            if i not in results:
                failures.append((i, used, "no result"))
                continue
            got = results[i]
            if args.tamper and i % 7 == 0:
                tamper(got)
            why = difference(expected(table), got)
            if why:
                failures.append((i, used, why))
        print("%s: %d of %d cases agree (rc %d)"
              % (impl, len(cases) - len(failures), len(cases), run.returncode))
        for i, used, why in failures[:6]:
            print("  case %d %s: %s" % (i, ",".join(used), why[:300]))
        if failures or run.returncode:
            status = 1
            if run.returncode:
                print(run.stderr.decode("utf-8", "replace")[-600:])
    if args.keep or status:
        print("cases in %s" % script)
    else:
        shutil.rmtree(work)
    return status


if __name__ == "__main__":
    sys.exit(main())
