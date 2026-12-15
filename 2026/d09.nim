type State = enum Up, Down, Left, Right, Queued

func opposite(dir: State): State =
    case dir
        of Up: Down
        of Down: Up
        of Left: Right
        of Right: Left
        of Queued: raiseAssert "not a direction"

func canTravel(dir: State, x, y, w, h: int): bool =
    case dir
        of Up: y > 0
        of Down: y < h - 1
        of Left: x > 0
        of Right: x < w - 1
        of Queued: raiseAssert "not a direction"

func travel(dir: State, i, w: int): int =
    case dir
        of Up: i - w
        of Down: i + w
        of Left: i - 1
        of Right: i + 1
        of Queued: raiseAssert "not a direction"

type Table = seq[set[State]]

var table: Table
var induced: Table
var queue: seq[int]

var w = 0
var h = 0

for line in lines stdin:
    w = 0

    for char in line:
        let state = case char
            of '#': {Queued}
            of '.': {Up, Down, Left, Right}
            of '|': {Queued, Up, Down}
            of '-': {Queued, Left, Right}
            of 'F': {Queued, Down, Right}
            of '7': {Queued, Down, Left}
            of 'L': {Queued, Up, Right}
            of 'J': {Queued, Up, Left}
            else: raiseAssert "unexpected char"

        if Queued in state:
            queue.add table.len

        table.add state
        induced.add {}

        inc w

    inc h

proc mark(i: int) =
    if Queued in table[i]:
        return

    table[i].incl Queued
    queue.add i

type Invalid = object of CatchableError

proc remDir(t: var Table, i: int, dir: State) =
    if dir in t[i]:
        if card(t[i] - {Queued}) <= 2:
            raise newException(Invalid, "reduced cell to unit")

        t[i].excl dir
        mark i

proc induceDir(i: int, dir: State) =
    if dir in induced[i]:
        return

    if dir notin table[i]:
        raise newException(Invalid, "induced impossible direction in cell")

    assert induced[i] <= table[i], $induced[i] & $table[i]

    induced[i].incl dir

    assert card(induced[i]) <= 2

    if card(induced[i]) == 2:
        if Queued notin table[i]:
            queue.add i

        var updDirs = table[i] - induced[i] - {Queued}

        for updDir in updDirs:
            table.remDir travel(updDir, i, w), updDir.opposite

        table[i] = induced[i]
        table[i].incl Queued

for x in 0..<w:
    table.remDir x, Up
    table.remDir x + w * (h - 1), Down

for y in 0..<h:
    table.remDir w * y, Left
    table.remDir w - 1 + w * y, Right

proc reduceForward() =
    while queue.len > 0:
        let i = queue.pop

        table[i].excl Queued

        let x = i %% w
        let y = i /% w

        for dir in {Up, Down, Left, Right} - table[i]:
            if not canTravel(dir, x, y, w, h):
                continue

            table.remDir travel(dir, i, w), dir.opposite

        if card(table[i]) == 2:
            for dir in table[i]:
                induceDir travel(dir, i, w), dir.opposite

reduceForward()

proc cost(): int =
    var t = 0

    for i in 0..<h:
        for j in 0..<w:
            let s = table[w * i + j]

            let b =
                if s == {Up, Down}: 2
                elif s == {Left, Right}: 3
                elif s == {Down, Right}: 5
                elif s == {Down, Left}: 7
                elif s == {Up, Right}: 11
                elif s == {Up, Left}: 13
                else: 0

            let m = 1 + i + 1000 * j

            t += b * m

    return t

echo cost()

var backups: seq[(Table, Table, int)]

proc markAndFind(): int =
    var seed = 0

    while card(table[seed]) == 0: inc seed

    queue.add seed
    table[seed].incl Queued

    while queue.len > 0:
        let i = queue.pop

        for dir in table[i] - {Queued}:
            mark travel(dir, i, w)

    var next = -1
    var nextScore = -1

    for i in 0..<table.len:
        assert table[i] != {Queued}

        if card(table[i]) != 0:
            if Queued notin table[i]:
                raise newException(Invalid, "multiple trace partitions")

            table[i].excl Queued

            let score = case card(table[i])
                of 1: raiseAssert "illegal state"
                of 3:
                    case card(induced[i])
                        of 0: 2
                        of 1: 4
                        else: raiseAssert "illegal state"
                of 4:
                    case card(induced[i])
                        of 0: 1
                        of 1: 3
                        else: raiseAssert "illegal state"
                else: -1

            if score > nextScore:
                next = i
                nextScore = score

    return next

while true:
    try:
        reduceForward()

        let next = markAndFind()

        if next == -1: break

        var dir: State

        block findNext:
            for d in table[next] - induced[next]:
                dir = d
                break findNext

            raiseAssert "no candidate"

        var alt = table
        alt.remDir next, dir
        backups.add (alt, induced, next)

        induceDir next, dir
        induceDir travel(dir, next, w), opposite dir
    except Invalid:
        let (tableBak, inducedBak, nextBak) = backups.pop

        table = tableBak
        induced = inducedBak
        queue.setLen 0
        queue.add nextBak

echo cost()