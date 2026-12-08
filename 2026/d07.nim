import std/algorithm
import std/hashes
import std/strutils
import std/tables

type Location = object
    case
    of Abs:
        p: tuple[x, y: int]
    of Between:
        a, b: string
    of Rel:
        dx, dy: int
        to: string

func takeOne(token: string, i: var int): char =
    if token.len == i:
        raise newException(Exception, "unexpected end of token")

    let c = token[i]
    inc i
    c

func expect(token: string, i: var int, expected: char) =
    if takeOne(token, i) != expected:
        raise newException(Exception, "expected character '['")

func takeDigits(token: string, start: int, i: var int): string =
    while i < token.len:
        if token[i] notin '0'..'9':
            break

        inc i

    token[start..i - 1]

var locations: seq[tuple[target: string, location: Location]]

for line in lines stdin:
    let locDesc = line.split(" is ", maxsplit=1)

    let loc = locDesc[0]
    var desc = locDesc[1]

    let constraint = if desc.startsWith "at ":
        desc.removePrefix "at "

        let xy = desc.split(",", maxsplit=1)

        let x = parseInt xy[0]
        let y = parseInt xy[1]

        Abs(p: (x, y))
    elif desc.startsWith "between ":
        desc.removePrefix "between "

        let ab = desc.split(" and ", maxsplit=1)

        let a = ab[0]
        let b = ab[1]

        Between(a: a, b: b)
    else:
        let deltaTo = desc.split(" from ", maxsplit=1)

        let delta = deltaTo[0]
        let to = deltaTo[1]

        let dxy = delta.split(",", maxsplit=1)

        let dx = parseInt dxy[0]
        let dy = parseInt dxy[1]

        Rel(dx: dx, dy: dy, to: to)

    locations.add (loc, constraint)

var locs = newTable locations

proc get(loc: string): tuple[x, y: int] =
    case locs[loc]
        of Abs(p): p
        of Between(a, b):
            let pa = get a
            let pb = get b

            ((pa.x + pb.x) /% 2, (pa.y + pb.y) /% 2)
        of Rel(dx, dy, to):
            let p = get to
            (p.x + dx, p.y + dy)

let shovel = get "SHOVEL"
echo shovel.x, ",", shovel.y

var denseIds: Table[string, int]
var sparseIds: seq[string]

proc mapId(a: string): int =
    let id = denseIds.mgetOrPut(a, sparseIds.len)
    if id == sparseIds.len:
        sparseIds.add a
    id

type
    SparseEl = tuple[i: int, v: float]
    SparseRow = seq[SparseEl]
    MatrixRow = tuple[c: SparseRow, x, y: float]

var matrix: Table[int, MatrixRow]

func `*=` (r: var MatrixRow, m: float) =
    for i in 0..r.c.len - 1:
        r.c[i].v *= m

    r.x *= m
    r.y *= m

func subRow(l, r: MatrixRow, rm: float): MatrixRow =
    var il = 0
    var ir = 0

    result.x = l.x - r.x * rm
    result.y = l.y - r.y * rm

    while true:
        if ir == r.c.len:
            while il < l.c.len:
                result.c.add(l.c[il])
                inc il
            return

        if il == l.c.len:
            while ir < r.c.len:
                let c = r.c[ir]
                result.c.add((c.i, -c.v * rm))
                inc ir
            return

        let xl = l.c[il]
        let xr = r.c[ir]

        let i = min(xl.i, xr.i)
        var v = 0.0

        if xl.i == i:
            v += xl.v
            inc il

        if xr.i == i:
            v -= xr.v * rm
            inc ir

        if v != 0:
            result.c.add((i, v))

proc addRow(rowData: openArray[SparseEl], x: int, y: int) =
    var row: MatrixRow = (@rowData, float x, float y)

    row.c.sort do (a, b: SparseEl) -> int:
        return cmp(a.i, b.i)

    while true:
        let pivot = row.c[0].i

        if pivot in matrix:
            row = subRow(row, matrix[pivot], row.c[0].v)
        else:
            row *= 1.0 / row.c[0].v
            matrix[pivot] = row
            break

for (target, loc) in locations:
    let t = mapId target

    case loc
        of Abs(p):
            addRow [(t, 1.0)], p.x, p.y
        of Between(a, b):
            addRow [(t, 2.0), (mapId a, -1.0), (mapId b, -1.0)], 0, 0
        of Rel(dx, dy, u):
            addRow [(t, 1.0), (mapId u, -1.0)], dx, dy

let id = denseIds["X"]
var row = matrix[id]

var i = 0

while i < row.c.len:
    if row.c[i].i == id:
        inc i
        continue

    row = subRow(row, matrix[row.c[i].i], row.c[i].v)

echo int row.x, ",", int row.y
