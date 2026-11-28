#!/usr/bin/env python3
"""Mechanical FPC -> Blaise rewrites for the PasBuild port (docs/blaise-port.adoc).

Only changes that cannot alter behaviour are made here; each one is a rule in
the porting log (M-xxx).  Semantic changes (1-based strings, ownership, library
APIs) are left for review.

  fpc2blaise.py convert FILE...     rewrite files in place
  fpc2blaise.py fixcalls COMPILER PROGRAM UNITDIR... [--max N]
      compile PROGRAM repeatedly; for each "Bare reference to 'X' requires ()"
      diagnostic, insert "()" after X at the reported line and column (M-010)
"""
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


def convert(text):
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
    text = re.sub(r'\n[ \t]*\w+(\.\w+)*\.FreeObjects\s*:=\s*True\s*;[ \t]*(//[^\n]*)?(?=\n)', '', text)
    # M-010 (common cases): zero-argument calls need ()
    text = re.sub(r'\b(Create|Free|Clear|SetUp|TearDown)\s*;', r'\1();', text)
    text = re.sub(r'\binherited (Create|Destroy|SetUp|TearDown)\s*;', r'inherited \1();', text)
    # declarations keep their bare form: undo the call rewrite on headers
    text = re.sub(r'((?:constructor|destructor|procedure|function)\s+[\w.]*(?:Create|Free|Clear|SetUp|TearDown))\(\);',
                  r'\1;', text)
    return text


DIAG = re.compile(r"Bare reference to '([^']+)' requires \(\) for a call at line (\d+) col (\d+) in (\S+)")


def fixcalls(compiler, program, unitdirs, limit):
    args = [compiler, '--source', program, '--output', '/tmp/fpc2blaise-check']
    for d in unitdirs:
        args += ['--unit-path', d]
    for n in range(limit):
        r = subprocess.run(args, capture_output=True, text=True)
        out = r.stdout + r.stderr
        m = DIAG.search(out)
        if not m:
            errs = [l for l in out.splitlines() if not l.startswith('note:')]
            print('\n'.join(errs[-5:]) if errs else 'compiled')
            return n
        name, line, col, path = m.group(1), int(m.group(2)), int(m.group(3)), m.group(4)
        lines = open(path, encoding='utf-8').read().split('\n')
        s = lines[line - 1]
        # the reference starts at col (1-based); it ends with the last part of name
        last = name.split('.')[-1]
        start = col - 1
        at = s.find(last, start)
        if at < 0:
            sys.exit(f'cannot place () for {name} at {path}:{line}:{col}: {s!r}')
        end = at + len(last)
        lines[line - 1] = s[:end] + '()' + s[end:]
        open(path, 'w', encoding='utf-8').write('\n'.join(lines))
        print(f'{path}:{line}: {name}()')
    print('limit reached')
    return limit


if __name__ == '__main__':
    if len(sys.argv) >= 3 and sys.argv[1] == 'convert':
        for f in sys.argv[2:]:
            t = open(f, encoding='utf-8').read()
            open(f, 'w', encoding='utf-8').write(convert(t))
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
