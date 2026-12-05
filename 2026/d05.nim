import std/bitops
import std/sets
import std/strutils

type Op = object
    case
    of Mult, Div, Append:
        operand: int
    of Replace:
        source, target: string
    of Oct, Bksp:
        discard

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

var ops: seq[Op]

for token in split strip readAll stdin:
    var i = 0
    expect token, i, '['

    let nextChar = takeOne(token, i)

    let op = case nextChar
    of '*':
        Mult(operand: parseInt takeDigits(token, i, i))
    of '/':
        Div(operand: parseInt takeDigits(token, i, i))
    of 'o':
        expect token, i, 'c'
        expect token, i, 't'
        Oct()
    of 'b':
        expect token, i, 'k'
        expect token, i, 's'
        expect token, i, 'p'
        Bksp()
    of '0'..'9':
        let a = takeDigits(token, i - 1, i)

        if takeOne(token, i) == '-':
            expect token, i, '>'
            let b = takeDigits(token, i, i)
            Replace(source: a, target: b)
        else:
            dec i
            Append(operand: parseInt a)
    else:
        raise newException(Exception, "unexpected character '" & nextChar & "'")

    expect token, i, ']'

    if i != token.len:
        raise newException(Exception, "unexpected characters after end")

    ops.add op

proc solve(part2: static bool) =
    var sum = 0

    when not part2:
        var depth = 3

    var stackA: seq[int] = @[0]
    var stackB: seq[int]

    var seen: HashSet[int]

    while stackA.len != 0:
        when not part2:
            if depth == 0:
                break

            dec depth

        while stackA.len != 0:
            let state = pop stackA

            for op in ops:
                let result = case op
                of Mult(x):
                    state * x
                of Div(x):
                    state /% x
                of Append(x):
                    state * 10 + x
                of Replace(x, y):
                    parseInt replace($state, x, y)
                of Oct:
                    var shift = if state != 0: fastLog2 state else: 0
                    dec shift, shift %% 3

                    var a = 0

                    while true:
                        a *= 10
                        inc a, (state shr shift) and 7
                        if shift == 0:
                            break
                        dec shift, 3

                    a
                of Bksp:
                    state /% 10

                when part2:
                    if result > 9999:
                        continue

                if seen.containsOrIncl result:
                    continue

                inc sum, result
                add stackB, result

        swap stackA, stackB

    echo sum

solve false
solve true