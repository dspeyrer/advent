import std/strutils

let data = strip readFile("input")

var
    x = 0
    t = 0

for char in data:
    let
        i = "roygbv".find char
        a = (i - x) mod 6 + 6
        b = if a <= 6: a else: a - 6

    x = i
    t += b

echo t