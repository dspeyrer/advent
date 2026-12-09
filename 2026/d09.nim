type State = enum Up, Down, Left, Right, Queued

var table: seq[set[State]]
var induced: seq[set[State]]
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

proc remDir(x, y: int, dir: State) =
    let i = y * w + x

    if dir in table[i]:
        table[i].excl dir
        mark i

proc induceDir(x, y: int, dir: State) =
    let i = y * w + x

    if dir in induced[i]:
        return

    induced[i].incl dir

    assert card(induced[i]) <= 2

    if card(induced[i]) == 2:
        let enqueued = Queued in table[i]
        table[i] = induced[i]
        if enqueued:
            table[i].incl Queued
        mark i

for x in 0..<w:
    remDir x, 0, Up
    remDir x, h - 1, Down

for y in 0..<h:
    remDir 0, y, Left
    remDir w - 1, y, Right

while queue.len > 0:
    let i = queue.pop

    table[i].excl Queued

    let x = i %% w
    let y = i /% w

    if Up notin table[i] and y != 0:
        remDir x, y - 1, Down

    if Down notin table[i] and y != h - 1:
        remDir x, y + 1, Up

    if Left notin table[i] and x != 0:
        remDir x - 1, y, Right

    if Right notin table[i] and x != w - 1:
        remDir x + 1, y, Left

    if card(table[i]) == 2:
        if Up in table[i]:
            induceDir x, y - 1, Down

        if Down in table[i]:
            induceDir x, y + 1, Up

        if Left in table[i]:
            induceDir x - 1, y, Right

        if Right in table[i]:
            induceDir x + 1, y, Left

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

echo t