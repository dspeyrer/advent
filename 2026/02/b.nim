import std/strutils

let data = strip readFile("input")

var c: array[6, int]

for char in data:
    inc c["roygbv".find char]

var
    x = 0
    t = 0

for i, n in pairs c:
    if n == 0: continue

    if i != 0:
        t += x - i

    t += 6 * n

    x = i

echo t