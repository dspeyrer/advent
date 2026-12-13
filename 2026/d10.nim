import std/heapqueue
import std/sequtils
import std/strutils

import std/tables

let input = split(strip readAll stdin, "\n\n")

func solveRobot(cells: string, w, robot: int): int =
    var stackA, stackB: seq[int]
    var seen = newSeqWith(cells.len, false)
    var d = 0

    stackB.add robot

    while stackB.len != 0:
        swap stackA, stackB

        while stackA.len != 0:
            let i = stackA.pop

            if seen[i]:
                continue

            case cells[i]
            of '.': discard
            of '#': continue
            of 'S': return d
            else: raiseAssert "invalid character"

            seen[i] = true

            stackB.add i - 1
            stackB.add i + 1
            stackB.add i - w
            stackB.add i + w

        inc d

var t1 = 1

type SolveStep = tuple[depthBound, depth: int, robots: seq[int]]

proc `<`(a, b: SolveStep): bool = a.depthBound < b.depthBound

proc solveRobots(cells: string, w: int, robots: seq[int]): int =
    var distMap = newSeqWith(cells.len, -1)
    var stackA, stackB: seq[int]

    for i in 0..<cells.len:
        if cells[i] == 'S':
            stackA.add i

    var d = 0

    while stackA.len != 0:
        while stackA.len != 0:
            let i = stackA.pop

            if cells[i] == '#':
                continue

            if distMap[i] != -1:
                continue

            distMap[i] = d

            stackB.add i - 1
            stackB.add i + 1
            stackB.add i - w
            stackB.add i + w

        swap stackA, stackB
        inc d

    var queue: HeapQueue[SolveStep]
    var bound: Table[seq[int], int]

    queue.push (depthBound: -1, depth: 0, robots: robots)
    bound[robots] = -1

    while queue.len != 0:
        let (prevBound, depth, state) = queue.pop
        let curDepth = depth + 1

        if bound[state] != prevBound:
            continue

        for dir in [-w, -1, 1, w]:
            var res = state

            var ok = 0
            var minDist = 0

            for i in 0..<res.len:
                let resI = res[i] + dir

                if cells[resI] != '#':
                    res[i] = resI
                    inc ok

                minDist = max(minDist, distMap[res[i]])

            if ok == 0:
                continue

            if minDist == 0:
                return curDepth

            let curBound = curDepth + minDist

            func checkAddQueue(entry: var int): bool =
                if entry == 0 or entry > curBound:
                    entry = curBound
                    return true

            if checkAddQueue bound.mgetOrPut res:
                queue.push (depthBound: curBound, depth: curDepth, robots: res)

    return -1

var t2 = 1

for regionStr in input:
    let rows = regionStr.split "\n"
    let w = rows[0].len
    var cells = join rows

    var robots: seq[int]

    for i in 0..<cells.len:
        if cells[i] == '@':
            robots.add i
            cells[i] = '.'

    var s = 0

    for robot in robots:
        s += solveRobot(cells, w, robot)

    t1 *= s
    t2 *= solveRobots(cells, w, robots)

echo t1
echo t2
