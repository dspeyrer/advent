import std/algorithm
import std/strutils

var acc = 2026

proc takePrefix(s: var string, p: string): bool =
    if not s.startsWith p: return false
    s.removePrefix p
    return true

let input = stdin.readAll.strip.split "\n"

for line in input:
    var parts = line.split(" if ", maxsplit=1)

    if parts.len == 2:
        var c = parts[1]

        if c.takePrefix "acc < ":
            if acc >= parseInt c: continue
        else:
            assert c.takePrefix "acc > "
            if acc <= parseInt c: continue

    var i = parts[0]

    i.removePrefix "acc = "

    if i.takePrefix "acc + ":
        acc = acc + parseInt(i)
    else:
        i.removeSuffix " - acc"
        acc = parseInt(i) - acc

echo acc

type
    InstTy = enum Add, Sub
    Inst = tuple
        ty: InstTy
        op: int
    Cond = object
        case
        of None: discard
        of Lt, Gt: op: int

func satisfies(n: int, c: Cond): bool =
    case c
    of None(): true
    of Lt(op): n < op
    of Gt(op): n > op

func satAdd(a, b: int): int =
    if a == int.low:
        return int.low

    if a == int.high:
        return int.high

    return a + b

func satSub(a, b: int): int =
    if a == int.low:
        return int.high

    if a == int.high:
        return int.low

    return b - a

func apply(r: (int, int), i: Inst): (int, int) =
    result = case i.ty
        of Add: (r[0].satAdd i.op, r[1].satAdd i.op)
        of Sub: (r[1].satSub i.op, r[0].satSub i.op)

var prog: seq[(Inst, Cond)]

for line in input:
    var parts = line.split(" if ", maxsplit=1)

    var cond = None()

    if parts.len == 2:
        var c = parts[1]

        if c.takePrefix "acc < ":
            cond = Lt(op: parseInt c)
        else:
            assert c.takePrefix "acc > "
            cond = Gt(op: parseInt c)

    var i = parts[0]

    i.removePrefix "acc = "

    let ty =
        if i.takePrefix "acc + ":
            Add
        else:
            i.removeSuffix " - acc"
            Sub

    let op = parseInt i

    prog.add ((ty: ty, op: op), cond)

var split_point = prog.len * 5 /% 12 # inelegant :(

var prog_f = prog[0..<split_point]
var prog_b = prog[split_point..<prog.len]

var ranges = @[(int.low, int.high)]

var n = 0

for (i, c) in prog_f:
    inc n

    let l = ranges.len

    for j in 0..<l:
        let r = ranges[j]

        assert r[0] <= r[1]

        let a = r[0].satisfies c
        let b = r[1].satisfies c

        if a and b:
            ranges[j] = r.apply i
        elif a or b:
            let (rl, rr) =
                case c
                of Lt(op):
                    ((r[0], op - 1).apply i, (op, r[1]))
                of Gt(op):
                    ((r[0], op), (op + 1, r[1]).apply i)
                of None(): raiseAssert "unreachable"

            ranges[j] = rl
            ranges.add rr

var states, statesN: seq[int]
states.add 2026

n = 0

for j in 1..prog_b.len:
    inc n

    let (i, c) = prog_b[prog_b.len - j]

    while states.len != 0:
        let state = states.pop

        if not state.satisfies c:
            statesN.add state

        let prev =
            case i.ty
            of Add: state - i.op
            of Sub: i.op - state

        if prev.satisfies c:
            statesN.add prev

    swap states, statesN

var delta: seq[(int, bool)]

for (l, r) in ranges:
    delta.add (l, true)
    delta.add (r.satAdd 1, false)

delta.sort do (a, b: (int, bool)) -> int:
    return cmp(a[0], b[0])

states.sort

var pathSum = 0

var i = 0
var density = 0

block crossSum:
    for (x, d) in delta:
        while true:
            if i >= states.len: break crossSum
            if states[i] >= x: break

            pathSum += density
            inc i

        if d:
            inc density
        else:
            dec density

echo pathSum