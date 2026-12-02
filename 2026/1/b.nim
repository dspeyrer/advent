import std/syncio
import std/tables
import std/strutils
import std/heapqueue

var counts = CountTable[int]()

for line in lines("a.input"):
    inc counts, parseInt line

type Item = tuple[value: int, count: int]

proc `<`(x, y: Item): bool = x.count > y.count

var best = HeapQueue[Item]()

for x in pairs counts:
    if len(best) < 3:
        push best, x
    elif best[0] < x:
        discard replace(best, x)

echo best[0].value * best[1].value * best[2].value