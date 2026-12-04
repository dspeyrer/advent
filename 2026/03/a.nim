import std/sequtils

var rows: seq[seq[Natural]]

var w = 0

for line in lines "input":
    var row: seq[Natural]

    w = 0

    for char in line:
        if char == '#':
            row.add w
        inc w

    rows.add row

let h = rows.len

var table = newSeqWith(w * h, false)

for i, row in pairs rows:
    for j in row:
        table[i * w + j] = true

var count = 0

for i, row in pairs rows:
    for start, j in pairs row:
        for index in start + 1..row.len - 1:
            let right = row[index]
            let bottomRow = i + right - j

            if bottomRow >= h:
                break

            let rowBase = bottomRow * w

            if table[rowBase + j] and table[rowBase + right]:
                inc count

echo count