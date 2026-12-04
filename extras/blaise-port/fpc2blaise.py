#!/usr/bin/env python3
"""Mechanical FPC -> Blaise rewrites for the PasBuild port (docs/blaise-port.adoc).

Only changes that cannot alter behaviour are made here; each one is a rule in
the porting log (M-xxx).  Semantic changes (1-based strings, ownership, library
APIs) are left for review.

  fpc2blaise.py convert --once FILE...
      a unit's first conversion: every rule, the one-time ones included
  fpc2blaise.py convert FILE...     again: only the rules that are safe to repeat
  fpc2blaise.py fixcalls COMPILER PROGRAM UNITDIR... [--max N]
      compile PROGRAM repeatedly; for each "Bare reference to 'X' requires ()"
      diagnostic, insert "()" after X at the reported line and column (M-010)
"""
import os
import re
import subprocess
import sys

UNIT_MAP = {                      # M-002: FPC unit -> Blaise unit ('' drops it)
    'fpcunit': 'blaise.testing',
    'testregistry': '',
    'consoletestrunner': 'blaise.testing.runner.text',
    'fgl': 'Generics.Collections',
    'cthreads': '',
}


def rewrite_uses(clause):
    """Rewrite one uses-clause body (between 'uses' and ';')."""
    parts = [p for p in re.split(r',', clause)]
    out, seen = [], set()
    for p in parts:
        name = re.sub(r'\{[^}]*\}', '', p).strip()
        key = name.lower()
        if key in UNIT_MAP:
            new = UNIT_MAP[key]
            if not new or new.lower() in seen:
                continue
            p = p.replace(name, new)
            key = new.lower()
        if key and key in seen:
            continue
        seen.add(key)
        out.append(p)
    return ','.join(out)


def call_end(text, start):
    """Index just past the ')' matching the '(' at text[start]; -1 if none.
    Quoted strings and comments inside are skipped."""
    depth, i, n = 0, start, len(text)
    while i < n:
        c = text[i]
        if c == "'":
            j = text.find("'", i + 1)
            while j >= 0 and j + 1 < n and text[j + 1] == "'":
                j = text.find("'", j + 2)
            if j < 0:
                return -1
            i = j + 1
            continue
        if c == '{':
            j = text.find('}', i)
            i = (j + 1) if j >= 0 else n
            continue
        if c == '(':
            depth += 1
        elif c == ')':
            depth -= 1
            if depth == 0:
                return i + 1
        i += 1
    return -1


def split_args(inner):
    """Top-level comma-separated arguments of a call's inside."""
    args, depth, cur, i = [], 0, '', 0
    while i < len(inner):
        c = inner[i]
        if c == "'":
            j = inner.find("'", i + 1)
            while j >= 0 and j + 1 < len(inner) and inner[j + 1] == "'":
                j = inner.find("'", j + 2)
            j = len(inner) - 1 if j < 0 else j
            cur += inner[i:j + 1]
            i = j + 1
            continue
        if c in '([':
            depth += 1
        elif c in ')]':
            depth -= 1
        if c == ',' and depth == 0:
            args.append(cur)
            cur = ''
        else:
            cur += c
        i += 1
    args.append(cur)
    return args


def rewrite_calls(text, name, fn):
    """Apply fn(args, tail) -> (replacement, consumed_tail) to every call of name."""
    out, i = '', 0
    pat = re.compile(r'\b' + name + r'\s*\(', re.I)
    while True:
        m = pat.search(text, i)
        if not m:
            out += text[i:]
            return out
        open_at = m.end() - 1
        end = call_end(text, open_at)
        if end < 0:
            out += text[i:m.end()]
            i = m.end()
            continue
        args = split_args(text[open_at + 1:end - 1])
        rep, used = fn(args, text[end:])
        if rep is None:
            out += text[i:m.end()]
            i = m.end()
            continue
        out += text[i:m.start()] + rep
        i = end + used


def pos_rule(args, tail):
    """M-011: FPC Pos is 1-based with 0 for not found; Blaise is 0-based with -1."""
    call = 'Pos(' + ','.join(args) + ')'
    m = re.match(r'(\s*)(>|<>|=)(\s*)([01])\b', tail)
    if not m:
        return None, 0
    op, num = m.group(2), m.group(4)
    if op in ('>', '<>') and num == '0':
        new = '>= 0'
    elif op == '=' and num == '0':
        new = '< 0'
    elif op == '=' and num == '1':
        new = '= 0'
    else:
        return None, 0
    return call + m.group(1) + new, m.end()


def copy_rule(args, tail):
    """M-013: Copy(S, 1, N) starts at index 0 in Blaise."""
    if len(args) == 3 and args[1].strip() == '1':
        return 'Copy(' + args[0] + ', 0,' + args[2] + ')', 0
    return None, 0


def replace_rule(args, tail):
    """M-014: StringReplace(S, Old, New, [rfReplaceAll]) is StrUtils.ReplaceAll."""
    if len(args) == 4 and re.fullmatch(r'\s*\[\s*rfReplaceAll\s*\]\s*', args[3]):
        return 'ReplaceAll(' + ','.join(args[:3]) + ')', 0
    return None, 0


def segments(text):
    """Split Pascal source into (is_code, text) runs: comments ({ }, (* *),
    //) and string literals are not code.  Directives ({$...}) count as
    comments too."""
    out, i, n, start = [], 0, len(text), 0
    def flush(end):
        if end > start:
            out.append((True, text[start:end]))
    while i < n:
        c = text[i]
        if c == "'":
            j = i + 1
            while j < n:
                if text[j] == "'":
                    if j + 1 < n and text[j + 1] == "'":
                        j += 2
                        continue
                    break
                if text[j] == '\n':
                    break
                j += 1
            flush(i); out.append((False, text[i:j + 1])); i = start = j + 1
        elif c == '{':
            j = text.find('}', i); j = n - 1 if j < 0 else j
            flush(i); out.append((False, text[i:j + 1])); i = start = j + 1
        elif c == '(' and text.startswith('(*', i):
            j = text.find('*)', i + 2); j = n - 2 if j < 0 else j
            flush(i); out.append((False, text[i:j + 2])); i = start = j + 2
        elif c == '/' and text.startswith('//', i):
            j = text.find('\n', i); j = n if j < 0 else j
            flush(i); out.append((False, text[i:j])); i = start = j
        else:
            i += 1
    flush(n)
    return out


def outside_strings(text, fn):
    """Apply fn to the code of text, leaving comments and strings alone."""
    return ''.join(fn(t) if code else t for code, t in segments(text))

def char_literal_index(text):
    """M-020 for S[N] = 'c': the literal sits in a string segment, so the
    match spans code + string + code."""
    pat = re.compile(r"(\b\w+)\[(\d+)\](\s*(?:=|<>)\s*)'([^']|'')'")
    def rep(m):
        ch = m.group(4)
        return f"{m.group(1)}[{int(m.group(2)) - 1}]{m.group(3)}Ord('{ch}')"
    return pat.sub(rep, text)


def convert(text, fresh=False):
    # The one-time rules (M-011 Pos, M-013 Copy, M-020 indices) change what
    # a value means, so they run only on a unit's first conversion
    # (convert --once): run again, 'Pos(...) = 0' would be read as FPC's
    # 'not found' and inverted.
    # M-001: mode switches
    text = re.sub(r'\{\$mode [^}]*\}(\{\$H\+\})?\s*\n', '', text, flags=re.I)
    text = re.sub(r'\{\$modeswitch [^}]*\}\s*\n', '', text, flags=re.I)
    text = re.sub(r'\{\$H\+\}\s*\n', '', text)
    # M-002: unit names; a {$IFDEF UNIX}cthreads,{$ENDIF} guard goes with it
    text = re.sub(r'\{\$IFDEF UNIX\}\s*cthreads\s*,?\s*\{\$ENDIF\}\s*,?', '', text, flags=re.I)
    text = re.sub(r'(\buses\b)(.*?)(;)', lambda m: m.group(1) + rewrite_uses(m.group(2)) + m.group(3),
                  text, flags=re.I | re.S)
    # M-003: generics
    text = re.sub(r'\bspecialize\s+', '', text)
    text = re.sub(r'\bTFPGObjectList<', 'TList<', text)
    text = re.sub(r'\bTFPGList<', 'TList<', text)
    # M-004: owning lists own under ARC; FreeObjects is gone
    text = re.sub(r'\n[ \t]*\w+(\.\w+)*\.FreeObjects\s*:=\s*(?:True|False)\s*;[ \t]*(//[^\n]*)?(?=\n)', '', text)
    # M-011, M-013, M-014: Pos comparisons, Copy from the start, StringReplace
    if fresh:
        text = rewrite_calls(text, 'Pos', pos_rule)
        text = rewrite_calls(text, 'Copy', copy_rule)
    text = rewrite_calls(text, 'StringReplace', replace_rule)
    # M-015: the Ansi* prefix forms
    text = re.sub(r'\bAnsiStartsStr\(', 'StartsStr(', text)
    text = re.sub(r'\bAnsiEndsStr\(', 'EndsStr(', text)
    text = re.sub(r'\bAnsi(Starts|Ends|Contains)Text\(', r'\1Text(', text)
    # M-017: the classic integer names state no width in Blaise
    for old, new in (('Integer', 'Int'), ('Cardinal', 'UInt32'), ('DWord', 'UInt32'),
                     ('LongWord', 'UInt32'), ('LongInt', 'Int32'), ('Word', 'UInt16'),
                     ('SmallInt', 'Int16'), ('ShortInt', 'Int8'), ('Double', 'Float64'),
                     ('Single', 'Float32'), ('Extended', 'Float64')):
        text = outside_strings(text, lambda t, o=old, n=new: re.sub(r'(?<![\w.])' + o + r'\b', n, t))
    # M-019: ChDir is SetCurrentDir
    text = outside_strings(text, lambda t: re.sub(r'\bChDir\(', 'SetCurrentDir(', t))
    # M-020: a string indexed by a literal and compared with one character
    # is 1-based in FPC; Blaise indexes from 0 and S[N] is a byte
    def char_index(code):
        code = re.sub(r"(\b\w+)\[(\d+)\](\s*(?:=|<>)\s*)DirectorySeparator\b",
                      lambda m: f"{m.group(1)}[{int(m.group(2)) - 1}]{m.group(3)}Ord(DirectorySeparator[0])", code)
        return code
    if fresh:
        text = outside_strings(text, char_index)
        text = char_literal_index(text)
    # M-021: the date formats PasBuild uses, now
    for fmt, helper in (("'yyyy-mm-dd\"T\"hh:nn:ss'", 'TUtils.LocalTimestamp()'),
                        ("'yyyy-mm-dd''T''hh:nn:ss'", 'TUtils.LocalTimestamp()'),
                        ("'yyyy-mm-dd'", 'TUtils.LocalDateStamp()'),
                        ("'hh:nn:ss'", 'TUtils.LocalTimeOfDay()'),
                        ("'yyyy'", 'TUtils.CurrentYear()')):
        text = text.replace('FormatDateTime(' + fmt + ', Now)', helper)
    # M-022: StringOfChar is StrUtils.DupeString
    text = outside_strings(text, lambda t: re.sub(r'\bStringOfChar\(', 'DupeString(', t))
    # M-015: AnsiLowerCase / AnsiUpperCase / AnsiCompareText are the plain forms
    text = outside_strings(text, lambda t: re.sub(r'\bAnsi(LowerCase|UpperCase|CompareText|CompareStr|SameText|SameStr)\(', r'\1(', t))
    # M-024: PathDelim / sLineBreak are DirectorySeparator / LineEnding
    text = outside_strings(text, lambda t: re.sub(r'\bPathDelim\b', 'DirectorySeparator', re.sub(r'\bsLineBreak\b', 'LineEnding', t)))
    # M-023: Blaise has no TStrings; TStringList is the string list
    text = outside_strings(text, lambda t: re.sub(r'\bTStrings\b', 'TStringList', t))
    # M-012: member association is 'static', not 'class'
    text = re.sub(r'\bclass (var|function|procedure|property|operator)\b', r'static \1', text)
    # M-010 (common cases): zero-argument calls need ()
    # (outside string literals: generated source keeps its own form)
    text = outside_strings(text, lambda t: re.sub(r'\b(Create|Free|Clear|SetUp|TearDown)\s*;', r'\1();', t))
    text = re.sub(r'\binherited (Create|Destroy|SetUp|TearDown)\s*;', r'inherited \1();', text)
    # declarations keep their bare form: undo the call rewrite on headers
    text = re.sub(r'((?:constructor|destructor|procedure|function)\s+[\w.]*(?:Create|Free|Clear|SetUp|TearDown))\(\);',
                  r'\1;', text)
    return text


OVERLOAD = re.compile(r"Duplicate method '(\w+)\.(\w+)' \(missing 'overload' directive\?\) at line \d+ col \d+ in (\S+)")


def unit_file(path, program, unitdirs):
    if os.path.exists(path):
        return path
    for d in [os.path.dirname(program)] + list(unitdirs):
        for f in os.listdir(d):
            if f.lower() in (path.lower() + '.pas', path.lower() + '.pp', path.lower() + '.lpr'):
                return os.path.join(d, f)
    return path


def add_overload(path, cls, method):
    """M-018: mark every declaration of cls.method in its class 'overload'."""
    text = open(path, encoding='utf-8').read()
    m = re.search(r'\b' + cls + r'\s*=\s*class\b', text, re.I)
    if not m:
        return False
    end = re.search(r'\n\s*end;', text[m.end():])
    body_start, body_end = m.end(), m.end() + (end.start() if end else 0)
    body = text[body_start:body_end]
    out, i, changed = '', 0, False
    for d in re.finditer(r'\b(?:procedure|function|constructor|destructor)\s+' + method + r'\b', body, re.I):
        # the declaration ends at the first ';' outside parentheses
        j, depth = d.end(), 0
        while j < len(body):
            if body[j] == '(':
                depth += 1
            elif body[j] == ')':
                depth -= 1
            elif body[j] == ';' and depth == 0:
                break
            j += 1
        rest = body[j + 1:j + 40]
        out += body[i:j + 1]
        if not re.match(r'\s*overload\b', rest, re.I):
            out += ' overload;'
            changed = True
        i = j + 1
    out += body[i:]
    if changed:
        open(path, 'w', encoding='utf-8').write(text[:body_start] + out + text[body_end:])
    return changed


MISSING_UNIT = re.compile(r"(?:is declared in unit '([\w.]+)', which is not in the uses clause|it is in unit ([\w.]+): add 'uses [\w.]+')\) at line \d+ col \d+ in (\S+)")


def add_unit(path, unit):
    """Add unit to the file's first uses clause (the interface one)."""
    text = open(path, encoding='utf-8').read()
    m = re.search(r'\buses\b', text, re.I)
    if not m:
        return False
    names = text[m.end():text.index(';', m.end())]
    if re.search(r'\b' + re.escape(unit) + r'\b', names, re.I):
        return False
    text = text[:m.end()] + '\n  ' + unit + ',' + text[m.end():]
    open(path, 'w', encoding='utf-8').write(text)
    return True


DIAG = re.compile(r"(?:Bare reference to '([^']+)' requires \(\) for a call|Unknown class method '([^']+)' on type '\w+'|Unknown static member '([^']+)' on type '\w+') at line (\d+) col (\d+) in (\S+)")


def fixcalls(compiler, program, unitdirs, limit):
    args = [compiler, '--source', program, '--output', '/tmp/fpc2blaise-check']
    for d in unitdirs:
        args += ['--unit-path', d]
    for n in range(limit):
        r = subprocess.run(args, capture_output=True, text=True)
        out = r.stdout + r.stderr
        u = MISSING_UNIT.search(out)
        if u:
            unit = u.group(1) or u.group(2)
            path = unit_file(u.group(3), program, unitdirs)
            if add_unit(path, unit):
                print(f'{path}: uses {unit}')
                continue
        o = OVERLOAD.search(out)
        if o:
            path = unit_file(o.group(3), program, unitdirs)
            if add_overload(path, o.group(1), o.group(2)):
                print(f'{path}: {o.group(1)}.{o.group(2)} overload')
                continue
        m = DIAG.search(out)
        if not m:
            errs = [l for l in out.splitlines() if not l.startswith('note:')]
            print('\n'.join(errs[-5:]) if errs else 'compiled')
            return n
        name = m.group(1) or m.group(2) or m.group(3)
        line, col, path = int(m.group(4)), int(m.group(5)), m.group(6)
        if not os.path.exists(path):
            # semantic errors name the unit: find its file
            for d in [os.path.dirname(program)] + list(unitdirs):
                for f in os.listdir(d):
                    if f.lower() in (path.lower() + '.pas', path.lower() + '.pp', path.lower() + '.lpr'):
                        path = os.path.join(d, f)
                        break
                if os.path.exists(path):
                    break
        lines = open(path, encoding='utf-8').read().split('\n')
        s = lines[line - 1]
        # the reference starts at col (1-based); it ends with the last part of name
        last = name.split('.')[-1]
        start = col - 1
        # whole words only: Parse must not match inside Parser
        word = re.compile(r'\b' + re.escape(last) + r'\b')
        m2 = word.search(s, start)
        if m2:
            at = m2.start()
        else:
            hits = [h.start() for h in word.finditer(s, 0, start + len(last))]
            at = hits[-1] if hits else -1
        if at < 0 and line >= 2:
            # an expression continued from the line before
            prev = lines[line - 2]
            pat = re.compile(r'\b' + re.escape(last) + r'\b(?!\s*\()')
            hits = list(pat.finditer(prev))
            if hits:
                e = hits[-1].end()
                lines[line - 2] = prev[:e] + '()' + prev[e:]
                open(path, 'w', encoding='utf-8').write('\n'.join(lines))
                print(f'{path}:{line - 1}: {name}()')
                continue
        if at < 0:
            sys.exit(f'cannot place () for {name} at {path}:{line}:{col}: {s!r}')
        end = at + len(last)
        if s[end:].lstrip().startswith('('):
            print(f'stuck at {path}:{line}: {name} already has ()')
            return n
        lines[line - 1] = s[:end] + '()' + s[end:]
        open(path, 'w', encoding='utf-8').write('\n'.join(lines))
        print(f'{path}:{line}: {name}()')
    print('limit reached')
    return limit


if __name__ == '__main__':
    if len(sys.argv) >= 3 and sys.argv[1] == 'convert':
        once = sys.argv[2] == '--once'
        for f in sys.argv[3 if once else 2:]:
            t = open(f, encoding='utf-8').read()
            open(f, 'w', encoding='utf-8').write(convert(t, once))
    elif len(sys.argv) >= 4 and sys.argv[1] == 'fixcalls':
        rest = sys.argv[4:]
        limit = 500
        if '--max' in rest:
            i = rest.index('--max')
            limit = int(rest[i + 1])
            rest = rest[:i] + rest[i + 2:]
        fixcalls(sys.argv[2], sys.argv[3], rest, limit)
    else:
        print(__doc__)
        sys.exit(2)
