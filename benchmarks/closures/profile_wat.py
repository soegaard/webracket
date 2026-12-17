"""Insert counters into copies of WebRacket's folded WAT, never timed modules."""

import re
import subprocess


# Recognize instruction heads and skip quoted data, including escaped quotes.
TOKEN = re.compile(r'"(?:\\.|[^"\\])*"|;;[^\n]*|\)|\(([^\s()"]+)(?:\s+(\$[^\s()"]+))?')
FIXED = re.compile(r'\s*\(array\.new_fixed \$(Args|Free) (\d+)\b')


DISPATCH_ARITIES = {
    '$dispatch-nullary': 0, '$dispatch-unary': 1,
    '$dispatch-binary': 2, '$dispatch-ternary': 3,
}


# instructions : str -> iterator
#   Yield the span and immediate operands of each folded instruction in a function.
def instructions(text):
    stack = []
    caller = None
    for token in TOKEN.finditer(text):
        if token[0].startswith('('):
            if token[1] == 'func' and len(stack) == 1:
                caller = token[2]
            stack.append((token, []))
        elif token[0] == ')':
            head, children = stack.pop()
            if len(stack) == 1:
                caller = None
            if caller:
                yield caller, head, token.end(), children
                stack[-1][1].append(head)
    if stack:
        raise ValueError('Unbalanced WAT')


# call_key : str, match, list, str -> str or None
#   Count generated calls once, excluding generic-to-scalar adapters and dispatch internals.
def call_key(caller, head, children, text):
    target = head[2]
    # Generic entries can forward the existing $args to their own known
    # entry. The caller has already been counted at the dispatch site.
    if (head[1] == 'return_call' and target in (caller + '.known0', caller + '.known1')
            and children and children[-1][1] == 'local.get' and children[-1][2] == '$args'):
        return None
    # A scalar entry can forward to its own unboxed loop or multi-result worker.
    # Independent calls straight to that worker still count at the source arity.
    if (caller in DISPATCH_ARITIES
            or target in (caller + '.scalar', caller + '.results', caller + '.rec-f64', caller + '.try-f64',
                          caller + '.capture-f64')
            or (head[1] == 'return_call' and caller.endswith('.scalar')
                and target == caller.removesuffix('.scalar') + '.known1.scalar')
            or (head[1] == 'return_call' and target == caller + '.f64')
            or target == caller + '.count'
            or target == caller + '.packed'
            or target.startswith(caller + '.env')
            or (target.startswith('$label.cb') and not caller.startswith('$label.lp'))):
        return None
    if caller.startswith('$label.lp') and target in ('$Prim2', '$Prim3', '$Prim4', '$Prim5'):
        # The worker forwards its captures ahead of the actual arguments.
        hidden = sum(c[2] in ('$cb0', '$cb1', '$cb2') for c in children)
        arity = len(children) - hidden - 1  # final operand is the typed code reference
        if arity not in (1, 2) or children[-1][2] != '$callback':
            raise ValueError(f'Unexpected typed callback in {caller}')
        kind = 'indirect'
    elif target == '$ContinuationCode':
        arity = 1
        kind = 'indirect'
    elif target == '$BinaryClosureCode':
        arity = 2
        kind = 'indirect'
    elif target in DISPATCH_ARITIES:
        arity = DISPATCH_ARITIES[target]
        kind = 'indirect'
    elif target == '$ProcedureInvoker' or target.startswith('$label.'):
        kind = 'indirect' if target == '$ProcedureInvoker' else 'direct'
        entry = target.removesuffix('.packed').removesuffix('.discard').removesuffix('.count').removesuffix('.private').removesuffix('.f64').removesuffix('.results')
        if entry.endswith('.capture-f64'):
            arity = 1  # inline captures precede the unary argument
        elif entry.endswith(('.cps', '.rec-f64', '.try-f64')):
            arity = len(children)  # private worker has no environment argument
        elif entry.endswith('.scalar'):
            # Private tail helpers pass their captures before the source operands.
            worker = re.search(r'\.env([1-6])\.scalar$', entry)
            prefix = int(worker[1]) if worker else (0 if '.known0.' in entry else 1)
            arity = len(children) - prefix - int(target.endswith(('.count', '.packed')))
        else:
            args = children[1] if kind == 'indirect' else children[-1]
            # Rest procedures repack a fixed source argument list before entry.
            # Count the source arity and leave the repacking call intact.
            repacked = args[1] == 'call' and args[2] == '$repack-arguments'
            fixed = FIXED.match(text, args.end() if repacked else args.start())
            if not fixed or fixed[1] != 'Args':
                raise ValueError(f'Unrecognized call from {caller} to {target}')
            arity = int(fixed[2])
    else:
        return None
    position = 'tail' if head[1].startswith('return_') else 'normal'
    return f'{kind}.{position}.{arity}'


# instrument : Path, Path, str -> None
#   Preserve operand evaluation and tail calls by inserting stack-neutral increments.
def instrument(source, dest, module):
    text = source.read_text()
    counters = {}
    edits = []
    helpers = []

    # increment : str, str -> str
    #   Accumulate 64-bit counts even for long, allocation-heavy lattice runs.
    def increment(key, amount='(i64.const 1)'):
        name = counters.setdefault(key, f'$bench{len(counters)}')
        return f' (global.set {name} (i64.add (global.get {name}) {amount}))'

    for ty in ('Args', 'Free'):
        slots = increment(ty + '.slots', '(i64.extend_i32_u (array.len (local.get $a)))')
        helpers.append(f'(func $observe{ty} (param $a (ref ${ty})) (result (ref ${ty}))'
                       f'{increment(ty)} {slots} (local.get $a))')

    for caller, head, end, children in instructions(text):
        op, target = head[1], head[2]
        # Count each constructor once, separately from the overlapping
        # closure-width and array-length breakdowns below.
        if op.startswith(('struct.new', 'array.new')):
            if not target:
                raise ValueError(f'Unnamed constructor type in {caller}: {op}')
            edits.append((end - 1, increment(f"alloc.{op.split('.')[0]}.{target}")))
        if not target:
            continue
        if op.startswith('array.new') and target in ('$Args', '$Free'):
            edits.extend([(head.start(), f'(call $observe{target[1:]} '), (end, ')')])
        elif op == 'struct.new' and target == '$Pair':
            edits.append((end - 1, increment('Pair')))
        elif op in ('call', 'return_call') and target == '$expect-one-value':
            edits.append((end - 1, increment('expect-one-value')))
        elif op == 'struct.new' and re.fullmatch(r'\$Continuation[1-5]?', target):
            width = target[len('$Continuation'):] or '0'
            edits.append((head.end(), increment('closure.' + width)))
        elif op == 'struct.new' and target in (
                '$Closure', '$Closure1', '$Closure2', '$Closure3', '$ArrayClosure'):
            if target == '$ArrayClosure':
                fixed = FIXED.match(text, children[-1].start())
                width = fixed[2] if fixed and fixed[1] == 'Free' else 'dynamic'
            else:
                width = target[len('$Closure'):] or '0'
            edits.append((head.end(), increment('closure.' + width)))
        elif module in ('program', 'provider') and op == 'br' and target.startswith('$$'):
            # Named-let back edges transfer control without calling a procedure.
            edits.append((head.end(), increment('loop-jump')))
        elif module in ('program', 'provider') and op in ('call', 'call_ref', 'return_call', 'return_call_ref'):
            key = call_key(caller, head, children, text)
            if key:
                edits.append((head.end(), increment(key)))
                # Count the subset that can plausibly benefit from binary dispatch.
                # Read only a validated local, never re-evaluate a callee expression.
                if key in ('indirect.normal.2', 'indirect.tail.2') and not target.startswith('$Prim'):
                    proc = children[0]
                    if target == '$BinaryClosureCode':
                        edits.append((head.end(), increment('binary_exact_closure')))
                        continue
                    if proc[1] != 'local.get':
                        raise ValueError(f'Unexpected binary call operand in {caller}')
                    operand = f'(local.get {proc[2]})'
                    arity = f'(struct.get $ProcedureInfo $arity (struct.get $Procedure $info {operand}))'
                    edits.append((head.end(), f' (if (i32.and (ref.test (ref $Closure) {operand})'
                                  f' (ref.eq {arity} (ref.i31 (i32.const 4))))'
                                  f' (then {increment("binary_exact_closure")}))'))

    chunks = []
    pos = 0
    for index, value in sorted(edits):
        chunks.extend((text[pos:index], value))
        pos = index
    chunks.append(text[pos:].rstrip()[:-1])
    for key, name in counters.items():
        chunks.append(f'(global {name} (export "bench:{module}.{key}") (mut i64) (i64.const 0))')
    chunks.extend(helpers)
    chunks.append(')')
    subprocess.run(['wasm-tools', 'parse', '-o', dest, '-'], input=''.join(chunks).encode(), check=True)
    subprocess.run(['wasm-tools', 'validate', dest], check=True)
