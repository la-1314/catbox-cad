"""极简 AutoLISP 解释器 (仅覆盖 CATBOX 用到的子集)。

目的: 在没有 AutoCAD 的机器上直接执行 catbox.lsp, 把 entmake 生成的图元
捕获下来, 用于导出 DXF / PDF, 使 GitHub Actions 可自动出图。
只实现本文件所需的语法, 不是通用 LISP。
"""

import math
import re


class Sym(str):
    """符号(与字符串区分)"""
    __slots__ = ()


class Dot:
    """点对 (k . v), 即 DXF 组码"""
    __slots__ = ("k", "v")

    def __init__(self, k, v):
        self.k, self.v = k, v

    def __repr__(self):
        return "(%r . %r)" % (self.k, self.v)


class Lambda:
    __slots__ = ("params", "rest", "body", "env")

    def __init__(self, params, rest, body, env):
        self.params, self.rest, self.body, self.env = params, rest, body, env


# ---------------------------------------------------------------- reader
TOKEN = re.compile(r'"(?:[^"\\]|\\.)*"|;[^\n]*|[()\']|[^\s()\'"]+')


def tokenize(text):
    out = []
    for m in TOKEN.finditer(text):
        t = m.group(0)
        if t.startswith(";"):
            continue
        if t == "'":
            out.append("'")
        else:
            out.append(t)
    return out


def atom(t):
    if t.startswith('"'):
        return t[1:-1].replace('\\"', '"').replace("\\n", "\n").replace("\\\\", "\\")
    try:
        return int(t)
    except ValueError:
        pass
    try:
        return float(t)
    except ValueError:
        pass
    return Sym(t)


def parse(text):
    toks = tokenize(text)
    pos = 0

    def rd():
        nonlocal pos
        t = toks[pos]
        pos += 1
        if t == "'":
            return [Sym("quote"), rd()]
        if t == "(":
            lst = []
            while toks[pos] != ")":
                if toks[pos] == "." and len(lst):
                    pos += 1
                    v = rd()
                    assert toks[pos] == ")"
                    pos += 1
                    return Dot(lst[0], v)
                lst.append(rd())
            pos += 1
            return lst
        if t == ")":
            raise SyntaxError("unexpected )")
        return atom(t)

    forms = []
    while pos < len(toks):
        forms.append(rd())
    return forms


# ---------------------------------------------------------------- printer
def fmt(v):
    if v is None:
        return "nil"
    if v is True:
        return "T"
    if isinstance(v, Sym):
        return str(v)
    if isinstance(v, Dot):
        return "(%s . %s)" % (fmt(v.k), fmt(v.v))
    if isinstance(v, list):
        return "(" + " ".join(fmt(x) for x in v) + ")"
    if isinstance(v, float):
        return "%.4f" % v
    return str(v)


# ---------------------------------------------------------------- runtime
class Machine:
    def __init__(self):
        global _M
        _M = self
        self.entities = []      # 捕获到的 entmake 记录
        self.layers = {}        # name -> color
        self.vars = {"INSUNITS": 4, "OSMODE": 0, "CMDECHO": 0, "CLAYER": "0"}
        self.g = {}
        self.g.update(BUILTINS)
        self.g["T"] = True
        self.g["nil"] = None
        self.g["pi"] = math.pi

    # ---------------- eval
    def ev(self, x, env):
        if isinstance(x, Sym):
            if x in env:
                return env[x]
            if x in self.g:
                return self.g[x]
            raise NameError("unknown symbol: %s" % x)
        if not isinstance(x, list):
            return x
        if not x:
            return None
        f = x[0]
        if isinstance(f, Sym):
            sp = SPECIAL.get(str(f))
            if sp:
                return sp(self, x[1:], env)
        fn = self.ev(f, env)
        args = [self.ev(a, env) for a in x[1:]]
        return self.call(fn, args)

    def call(self, fn, args):
        if isinstance(fn, Sym):
            fn = self.g.get(str(fn))
        if isinstance(fn, list) and fn and str(fn[0]) == "lambda":
            fn = sf_lambda(self, fn[1:], {})
        if isinstance(fn, Lambda):
            env = dict(fn.env)
            for name, val in zip(fn.params, args):
                env[Sym(name)] = val
            if fn.rest is not None:
                env[Sym(fn.rest)] = args[len(fn.params):]
            r = None
            for b in fn.body:
                r = self.ev(b, env)
            return r
        if callable(fn):
            return fn(*args)
        raise TypeError("not a function: %r" % (fn,))

    def run(self, path):
        src = open(path, encoding="utf-8").read()
        for form in parse(src):
            self.ev(form, {})


def truthy(v):
    return v is not None and v is not False


# ---------------------------------------------------------------- special forms
def sf_quote(m, a, env):
    return a[0]


def sf_function(m, a, env):
    return m.ev(a[0], env)


def sf_defun(m, a, env):
    name = str(a[0])
    spec = a[1]
    params, rest, i = [], None, 0
    while i < len(spec):
        s = spec[i]
        if str(s) == "/":
            rest = None
            i += 1
            break
        params.append(str(s))
        i += 1
    lam = Lambda(params, rest, a[2:], dict(env))
    m.g[name] = lam
    return Sym("c:" + name) if False else Sym(name)


def sf_lambda(m, a, env):
    spec = a[0]
    params, i = [], 0
    while i < len(spec):
        if str(spec[i]) == "/":
            i += 1
            break
        params.append(str(spec[i]))
        i += 1
    return Lambda(params, None, a[1:], dict(env))


def sf_setq(m, a, env):
    val = None
    for i in range(0, len(a), 2):
        name = Sym(a[i])
        val = m.ev(a[i + 1], env)
        env[name] = val
        m.vars[str(name)] = val
    return val


def sf_if(m, a, env):
    if truthy(m.ev(a[0], env)):
        return m.ev(a[1], env)
    if len(a) > 2:
        return m.ev(a[2], env)
    return None


def sf_progn(m, a, env):
    r = None
    for b in a:
        r = m.ev(b, env)
    return r


def sf_foreach(m, a, env):
    var = Sym(a[0])
    seq = m.ev(a[1], env) or []
    r = None
    for item in seq:
        env[var] = item
        for b in a[2:]:
            r = m.ev(b, env)
    return r


def sf_while(m, a, env):
    r = None
    while truthy(m.ev(a[0], env)):
        for b in a[1:]:
            r = m.ev(b, env)
    return r


def sf_and(m, a, env):
    v = True
    for e in a:
        v = m.ev(e, env)
        if not truthy(v):
            return None
    return v


def sf_or(m, a, env):
    for e in a:
        v = m.ev(e, env)
        if truthy(v):
            return v
    return None


def sf_repeat(m, a, env):
    n = int(m.ev(a[0], env))
    r = None
    for _ in range(n):
        for b in a[1:]:
            r = m.ev(b, env)
    return r


SPECIAL = {
    "quote": sf_quote, "function": sf_function, "defun": sf_defun,
    "lambda": sf_lambda, "setq": sf_setq, "if": sf_if, "progn": sf_progn,
    "foreach": sf_foreach, "while": sf_while, "and": sf_and, "or": sf_or,
    "repeat": sf_repeat,
}


# ---------------------------------------------------------------- builtins
def _arr(v):
    return list(v) if isinstance(v, list) else []


def bi_list(*a):
    return list(a)


def bi_cons(a, b):
    if isinstance(b, list):
        return [a] + b
    return Dot(a, b)


def bi_append(*a):
    out = []
    for i, v in enumerate(a):
        if isinstance(v, list):
            out.extend(v)
        elif isinstance(v, Dot) and i == len(a) - 1:
            return Dot(out, v) if out else v
        elif v is None:
            continue
    return out


def bi_apply(fn, args):
    return _M.call(fn, _arr(args))


def bi_mapcar(fn, seq):
    return [_M.call(fn, [x]) for x in _arr(seq)]


def bi_entmake(lst):
    """AutoLISP 的 DXF 列表是扁平结构: (0 . "LINE") (8 . "CUT") (10 x y)
    即点值会被 (cons 10 pt) 展开成连续的数值元素, 需按组码重新归并。"""
    if not isinstance(lst, list):
        return None
    pairs = []
    i = 0
    while i < len(lst):
        item = lst[i]
        if isinstance(item, Dot):
            pairs.append((int(item.k), item.v))
            i += 1
        elif isinstance(item, list) and item and isinstance(item[0], (int, float)):
            # (cons 10 pt) 被展开成 (10 x y) 的子表
            code = int(item[0])
            nums = [float(v) for v in item[1:] if isinstance(v, (int, float))
                    and not isinstance(v, bool)]
            pairs.append((code, nums[0] if len(nums) == 1 else nums))
            i += 1
        elif isinstance(item, (int, float)) and not isinstance(item, bool):
            code = int(item)
            nums = []
            j = i + 1
            while j < len(lst) and isinstance(lst[j], (int, float)) \
                    and not isinstance(lst[j], bool):
                nums.append(float(lst[j]))
                j += 1
            pairs.append((code, nums[0] if len(nums) == 1 else nums))
            i = j
        else:
            i += 1
    if not pairs:
        return None
    etype = str(pairs[0][1])
    if etype == "LAYER":
        d = dict(pairs)
        _M.layers[str(d.get(2, "0"))] = int(d.get(62, 7))
        _M.vars["CLAYER"] = str(d.get(2, "0"))
        return lst
    _M.entities.append({"type": etype, "pairs": pairs})
    return lst


def bi_getvar(name):
    return _M.vars.get(str(name))


def bi_setvar(name, val):
    _M.vars[str(name)] = val
    return val


def bi_tblsearch(*a):
    return None


def bi_wcmatch(s, pat):
    import fnmatch
    return fnmatch.fnmatch(str(s).upper(), str(pat).upper())


def _num(x):
    if isinstance(x, bool):
        return 1.0 if x else 0.0
    return float(x)


def _add(*a):
    return sum(_num(x) for x in a)


def _sub(a, *r):
    v = _num(a)
    for x in r:
        v -= _num(x)
    return -v if not r else v


def _mul(*a):
    v = 1.0
    for x in a:
        v *= _num(x)
    return v


def _div(a, *r):
    v = _num(a)
    for x in r:
        v /= _num(x)
    return v


def _min(*a):
    return min(_num(x) for x in a)


def _max(*a):
    return max(_num(x) for x in a)


def _car(x):
    return x[0] if isinstance(x, list) and x else (x.k if isinstance(x, Dot) else None)


def _cdr(x):
    if isinstance(x, list):
        return x[1:] if len(x) > 1 else None
    return x.v if isinstance(x, Dot) else None


def _nth(lst, i):
    lst = _arr(lst)
    return lst[int(i)] if 0 <= int(i) < len(lst) else None


def _length(x):
    return len(x) if x is not None and hasattr(x, "__len__") else 0


def _eq(a, b):
    if isinstance(a, (int, float)) and isinstance(b, (int, float)) \
            and not isinstance(a, bool) and not isinstance(b, bool):
        return True if abs(a - b) < 1e-9 else None
    return True if a == b else None


def _princ(*a):
    return None


def _abs(x):
    return abs(_num(x))


def _sqrt(x):
    return math.sqrt(_num(x))


def _strcat(*a):
    return "".join("" if x is None else str(x) for x in a)


BUILTINS = {
    "list": bi_list, "cons": bi_cons, "append": bi_append,
    "apply": bi_apply, "mapcar": bi_mapcar, "entmake": bi_entmake,
    "getvar": bi_getvar, "setvar": bi_setvar, "tblsearch": bi_tblsearch,
    "wcmatch": bi_wcmatch, "min": _min, "max": _max,
    "+": _add, "-": _sub, "*": _mul, "/": _div,
    "car": _car, "cdr": _cdr, "cadr": lambda x: _car(_cdr(x)),
    "caddr": lambda x: _car(_cdr(_cdr(x))),
    "last": lambda x: _arr(x)[-1] if _arr(x) else None,
    "nth": _nth, "length": _length, "=": _eq, "/=": lambda a, b: None if _eq(a, b) else True,
    "<": lambda a, b: True if _num(a) < _num(b) else None,
    ">": lambda a, b: True if _num(a) > _num(b) else None,
    "not": lambda x: None if truthy(x) else True, "null": lambda x: None if truthy(x) else True,
    "princ": _princ, "abs": _abs, "sqrt": _sqrt,
    "strcat": _strcat, "command": lambda *a: None, "strcase": lambda s, *a: str(s).upper(),
    "float": _num, "itoa": lambda i: str(int(i)),
    "fix": lambda x: int(_num(x)), "sin": lambda a: math.sin(_num(a)),
    "cos": lambda a: math.cos(_num(a)), "atan": lambda a, *b: math.atan(_num(a)),
}

_M = None


def load(path):
    """执行 LISP 文件, 返回 (entities, layers)"""
    global _M
    _M = Machine()
    _M.run(path)
    return _M.entities, _M.layers


def run_command(machine, name):
    fn = machine.g.get(name)
    if fn is None:
        raise NameError("command not found: %s" % name)
    machine.call(fn, [])
