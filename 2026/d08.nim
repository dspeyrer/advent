import std/algorithm
import std/strutils

var seed = readLine stdin
removePrefix seed, "Seed: "
var ext = seed

var startLine = readLine stdin
removePrefix startLine, "Password start: "
let start = parseInt(startLine) - 1

var lenLine = readLine stdin
removePrefix lenLine, "Password length: "
let len = parseInt(lenLine)

var values: seq[int]

for i in 0..<ext.len:
    values.add -1

var i = 0

while ext.len < start + len:
    let j = len ext
    ext &= ext[i..i * 2]
    ext.reverse j, ext.len - 1
    for k in j..<ext.len:
        values.add i * 2 + j - k
    inc i

echo join ext[start..<start + len]

proc isqrt(a: int): int =
    if a < 2: return a

    var l = 0
    var r = a

    while l < r:
        var m = (l + r) shr 1

        let sq =
            try: m * m
            except OverflowDefect: -1

        if sq == -1 or sq > a:
            r = m
            continue

        if sq < a:
            l = m + 1
            continue

        return m

    return l - 1

var str = ""
let offStart = start + 100000000000000

for i in offStart..<offStart + len:
    var j = i

    while j >= seed.len:
        j -= seed.len
        let n = (isqrt(8 * j + 1) - 1) shr 1
        let base = (n * n + n) shr 1
        j = 2 * n + base - j

    str &= seed[j]

echo str