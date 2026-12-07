import std/sequtils
import std/strutils
import std/tables

var denseIds: Table[string, int]
var sparseIds: seq[string]

proc mapId(a: string): int =
    let id = denseIds.mgetOrPut(a, sparseIds.len)
    if id == sparseIds.len:
        sparseIds.add a
    id

var adj: seq[seq[int]]

proc addLink(a, b: int) =
    while adj.len <= a:
        adj.add @[]
    adj[a].add b

for line in lines stdin:
    let splitIdx = line.find '-'

    assert splitIdx != -1

    let id = mapId line[0..splitIdx - 1]

    for idStr in line[splitIdx + 1..line.len - 1].split ',':
        let tgt = mapId idStr

        addLink id, tgt
        addLink tgt, id

var cursor = -1

for node, links in adj:
    if links.len == 2:
        cursor = node
        break

proc isqrt(a: int): int =
    if a < 2: return a

    var l = 0
    var r = a

    while l < r:
        var m = (l + r) shr 1

        if m * m < a:
            l = m + 1
            continue

        if m * m > a:
            r = m
            continue

        return m

    raiseAssert "not a perfect square"

let w = adj.len.isqrt
let d = w /% 2 - 1

assert w %% 2 == 1

var a = -1
var b = -1

for i in 0..d:
    var nextA = -1
    var nextB = -1

    for nb in adj[cursor]:
        if nb == a:
            continue

        if nb == b:
            continue

        if nextA == -1:
            nextA = nb
        else:
            nextB = nb
            break

    a = nextA
    b = nextB

    block findNext:
        for c in adj[nextA]:
            if c == cursor:
                continue

            if c in adj[nextB]:
                cursor = c
                break findNext

        raiseAssert "no diagonally adjacent node"

echo sparseIds[cursor]

proc traverse1(source, orth, back: int, cb: proc (node, orth, i: int): bool): bool =
    var cursor = source
    var prev = back
    var pair = orth

    var i = 0

    while true:
        inc i

        block findNext:
            for nb in adj[cursor]:
                if nb == prev:
                    continue

                if nb == pair:
                    continue

                for c in adj[nb]:
                    if c == cursor:
                        continue

                    if c in adj[pair]:
                        pair = c
                        prev = cursor
                        cursor = nb

                        if cb(cursor, pair, i):
                            return true
                        break findNext

            return false

proc traverse2(source, orth: int, cb: proc (node, orth, i: int): bool): int =
    if cb(source, orth, 0):
        return -1

    var marker = -1

    let found = traverse1(source, orth, -1) do (node, orth, i: int) -> bool:
        if marker == -1:
            marker = node
        cb node, orth, -i

    if found:
        return -1

    if traverse1(source, orth, marker, cb):
        return -1

    return marker

type State = object
    case
    of None:
        discard
    of Main, Edge:
        x: int

var row = newSeqWith(adj.len, None())
let tgt = denseIds[$2026]

discard traverse2(tgt, adj[tgt][0]) do (node, orth, i: int) -> bool:
    row[node] = Main(x: i)
    row[orth] = Edge(x: i)
    false

proc locate(targetStr: string): tuple[x, y: int] =
    let target = denseIds[targetStr]
    var dir0 = adj[target][0]

    var c = (0, 0)

    let cb = proc (node, orth, i: int): bool =
        case row[node]
            of None: return false
            of Main(x): c = (x, i.abs)
            of Edge(x): c = (x, -1 - i.abs)
        true

    let marker = traverse2(target, dir0, cb)

    if marker != -1:
        assert traverse2(target, marker, cb) == -1

    return c

let known = [
    ((47, 30), locate $1),
    ((29, 59), locate $2),
    ((56, 35), locate $3),
]

var foundSoln = false

for flip in [false, true]:
    for mx in [-1, 1]:
        for my in [-1, 1]:
            block checkSoln:
                var soln: tuple[x, y: int]

                for i, (reference, delta) in known:
                    let (rx, ry) = reference
                    var (dx, dy) = delta

                    if flip:
                        swap dx, dy
                    dx *= mx
                    dy *= my

                    let c = (rx + dx, ry + dy)

                    if i == 0: soln = c
                    elif soln != c: break checkSoln

                assert not foundSoln

                echo soln.x, ",", soln.y
                foundSoln = true

assert foundSoln