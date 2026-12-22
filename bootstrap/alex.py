"""Compile byte-oriented Alex grammars to portable Haskell for UHS.

Supports the unwrapped latin1 interface (alexGetByte / AlexInput), named
sets, regular macros, set subtraction and start codes. Actions remain
ordinary Haskell. Reject unsupported features rather than dropping rules.
"""
import argparse
from collections import defaultdict
from pathlib import Path
import re


class Pattern:
    def __init__(self, text, macros):
        self.text, self.pos, self.macros = text, 0, macros

    def peek(self):
        return self.text[self.pos:self.pos+1]

    def take(self, expected=None):
        c = self.peek()
        if not c or (expected and c != expected):
            raise ValueError(f'expected {expected or "character"} at {self.text[self.pos:]!r}')
        self.pos += 1
        return c

    def skip(self):
        while self.peek().isspace():
            self.pos += 1

    def char(self):
        c = self.take()
        if c == '\\':
            c = self.take()
            if c == 'x':
                c = chr(int(self.take()+self.take(),16))
            elif c.isdigit():
                while self.peek().isdigit():
                    c += self.take()
                c = chr(int(c))
            else:
                c = {'n':'\n','t':'\t','r':'\r','f':'\f','v':'\v','a':'\a','b':'\b'}.get(c,c)
        if ord(c) > 255:
            raise ValueError('non-byte literal in latin1 grammar')
        return ord(c)

    def macro(self):
        m = re.match(r'[$@]\w+',self.text[self.pos:])
        if not m or m[0] not in self.macros:
            raise ValueError(f'unknown macro: {self.text[self.pos:]}')
        self.pos += len(m[0])
        return self.macros[m[0]]

    def charset(self):
        self.take('[')
        chars = set()
        invert = self.peek() == '^'
        if invert:
            self.take()
        while True:
            self.skip()
            if self.peek() == ']':
                self.take()
                break
            if self.peek() == '$':
                chars.update(self.macro()[1])
            else:
                lo = self.char()
                if self.peek() == '-':
                    self.take()
                    hi = self.char()
                    if hi < lo:
                        raise ValueError('descending character range')
                    chars.update(range(lo,hi+1))
                else:
                    chars.add(lo)
        return ('set',set(range(256))-chars if invert else chars)

    def atom(self):
        ch = self.peek()
        if ch in ('$', '@'):
            return self.macro()
        if ch == '[':
            return self.charset()
        if ch == '(':
            self.take()
            result = self.expression()
            self.take(')')
            return result
        if ch == '"':
            self.take()
            result = []
            while self.peek() != '"':
                result.append(('set',{self.char()}))
            self.take()
            return ('cat',result)
        if ch == '.':
            self.take()
            return ('set',set(range(256))-{10})
        if ch in '^/{}<>*+?#':
            raise ValueError(f'unsupported expression {self.text[self.pos:]}')
        return ('set',{self.char()})

    def expression(self):
        alternatives = []
        while True:
            items = []
            self.skip()
            while self.peek() and self.peek() not in ')|':
                item = self.atom()
                self.skip()
                while self.peek() == '#':
                    self.take()
                    self.skip()
                    right = self.atom()
                    if item[0] != 'set' or right[0] != 'set':
                        raise ValueError('subtraction requires two character sets')
                    item = ('set',item[1]-right[1])
                    self.skip()
                if self.peek() in ('?', '*', '+'):
                    item = (self.take(),item)
                items.append(item)
                self.skip()
            if not items:
                raise ValueError('empty alternative')
            alternatives.append(items[0] if len(items)==1 else ('cat',items))
            if self.peek() != '|':
                return alternatives[0] if len(alternatives)==1 else ('alt',alternatives)
            self.take()

    def parse(self):
        tree = self.expression()
        if self.peek():
            raise ValueError(f'unexpected {self.text[self.pos:]}')
        return tree


class Automaton:
    def __init__(self):
        self.edges = []
        self.finals = {}
        self.starts = {'0': self.state()}

    def state(self):
        self.edges.append([])
        return len(self.edges)-1

    def compile(self, tree, start, end):
        op, x = tree
        if op == 'set':
            self.edges[start].append((x,end))
        elif op == 'cat':
            for i,part in enumerate(x):
                dest = end if i+1 == len(x) else self.state()
                self.compile(part,start,dest)
                start = dest
        elif op == 'alt':
            for part in x:
                self.compile(part,start,end)
        else:
            a,b = self.state(),self.state()
            self.edges[start].append((None,a))
            self.compile(x,a,b)
            self.edges[b].append((None,end))
            if op in '*?':
                self.edges[start].append((None,end))
            if op in '*+':
                self.edges[b].append((None,a))

    def add(self, codes, tree, action):
        start,end = self.state(),self.state()
        self.compile(tree,start,end)
        self.finals[end] = action
        for code in codes:
            if code not in self.starts:
                self.starts[code] = self.state()
            self.edges[self.starts[code]].append((None,start))

    def close(self, states):
        queue = list(states)
        seen = set(queue)
        for i in queue:
            for chars,n in self.edges[i]:
                if chars is None and n not in seen:
                    queue.append(n)
                    seen.add(n)
        return frozenset(seen)

    def dfa(self):
        # Subset construction. The earliest rule wins equal-length ties.
        states = [self.close([i]) for i in self.starts.values()]
        index = {s:i for i,s in enumerate(states)}
        rows, accept = [], []
        for s in states:
            accept.append(min((self.finals[i] for i in s if i in self.finals),default=0))
            successors = defaultdict(set)
            for i in s:
                for chars,n in self.edges[i]:
                    if chars is not None:
                        for c in chars:
                            successors[c].add(n)
            row = [0]*256
            for c in sorted(successors):
                t = self.close(successors[c])
                if t not in index:
                    index[t] = len(states)
                    states.append(t)
                row[c] = index[t]+1
            rows.append(row)
        if any(accept[:len(self.starts)]):
            raise ValueError('nullable token would not advance input')
        # Collapse byte columns with identical transitions in every row.
        columns = {}
        classes = [columns.setdefault(col,len(columns)) for col in zip(*rows)]
        table = [n for row in zip(*columns) for n in row]
        return classes,accept,table


def parse(src):
    blocks = re.fullmatch(r'(?ms)(.*?)^\{\s*\n(.*?)^\}\s*\n(.*?)^\w+\s*:-\s*\n(.*?)^\{\s*\n(.*?)^\}\s*',src)
    if not blocks:
        raise ValueError('expected header, definitions, rules and footer')
    _,header,defs,rules,footer = blocks.groups()
    macros = {}
    definitions = []
    for line in defs.splitlines():
        line = re.split(r'\s+--',line,maxsplit=1)[0].strip()
        if not line or line.startswith('--') or line == '%encoding "latin1"':
            continue
        m = re.fullmatch(r'([$@]\w+)\s*=\s*(.*)',line)
        if m:
            definitions.append([m[1],m[2]])
        elif line.startswith('|') and definitions:
            definitions[-1][1] += ' '+line
        else:
            raise ValueError(f'unsupported directive: {line}')
    for name,expr in definitions:
        tree = Pattern(expr,macros).parse()
        if name.startswith('$') and tree[0] != 'set':
            raise ValueError(f'{name} must denote a character set')
        macros[name] = tree
    machine = Automaton()
    actions = []
    lines = iter(rules.splitlines())
    for line in lines:
        if not line.strip() or line.lstrip().startswith('--'):
            continue
        m = re.fullmatch(r'\s*<([a-zA-Z_0-9,]+)>\s*(.+?)\s+\{(.*)',line)
        if not m:
            raise ValueError(f'unsupported rule: {line}')
        code = m[3]
        while not re.search(r'\}\s*(?:--[^\n]*)?$',code):
            code += '\n'+next(lines)
        action = re.sub(r'\}\s*(?:--[^\n]*)?$','',code).strip()
        actions.append(action)
        machine.add(m[1].split(','), Pattern(m[2],macros).parse(),len(actions))
    return header,footer,machine,actions


def packed(name, values, width=1):
    chunks = []
    raw = b''.join(x.to_bytes(width,'little') for x in values)
    for start in range(0,len(raw),192):
        chunks.append('"'+''.join('\\'+str(x) for x in raw[start:start+192])+'"')
    return name+' = AlexBytes.pack (concat ['+',\n  '.join(chunks)+'])'


def generate(src):
    header,footer,machine,actions = parse(src)
    classes,accept,table = machine.dfa()
    cols = max(classes)+1
    if len(accept) > 65535 or len(actions) > 255:
        raise ValueError('scanner exceeds table representation')
    body = [header,'import qualified Data.ByteString.Char8 as AlexBytes',footer,
            'data AlexReturn a = AlexEOF | AlexError AlexInput | AlexSkip AlexInput Int | AlexToken AlexInput Int a']
    for i,name in enumerate(machine.starts):
        if name != '0':
            body.extend([name+' :: Int',name+' = '+str(i)])
    body.extend([packed('alexClasses',classes), packed('alexAccept',accept), packed('alexTable',table,2)])
    body.append('''alexByte bytes i = fromEnum (AlexBytes.index bytes i)
alexNext state byte =
  let i = 2*(state*%d + alexByte alexClasses byte)
  in alexByte alexTable i + 256*alexByte alexTable (i+1)

alexScan input sc = case alexGetByte input of
  Nothing -> AlexEOF
  Just _ -> scan sc input 0 (AlexError input)
  where
    scan state currentInput !n !best = case alexGetByte currentInput of
      Nothing -> best
      Just (byte,rest) ->
        let nextState = alexNext state (fromIntegral byte) - 1
        in if nextState < 0 then best else
             let rule = alexByte alexAccept nextState
                 found = if rule == 0 then best else AlexToken rest (n+1) (alexAction rule)
             in scan nextState rest (n+1) found
''' % cols)
    for i,action in enumerate(actions,1):
        body.append('alexAction '+str(i)+' = (\n  '+action.replace('\n','\n  ')+')')
    return '{-# LANGUAGE BangPatterns #-}\n'+'\n'.join(body)+'\n'


if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('grammar',type=Path)
    p.add_argument('-o',type=Path,required=True)
    args = p.parse_args()
    if args.grammar.resolve() == args.o.resolve():
        p.error('output must be separate from the source grammar')
    code = generate(args.grammar.read_text(encoding='utf8'))
    args.o.parent.mkdir(parents=True,exist_ok=True)
    args.o.write_text(code,encoding='utf8',newline='\n')
