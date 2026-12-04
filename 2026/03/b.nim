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
var prefix = newSeqWith(w * h, w)

for i, row in pairs rows:
    var p = 0

    for index, j in pairs row:
        table[i * w + j] = true
        for k in p..j:
            prefix[i * w + k] = index
        p = j + 1

var count = 0

for i, row in pairs rows:
    for start, j in pairs row:
        if j == h - 1:
            break

        for index in start + 1..row.len - 1:
            let right = row[index]
            let bottomRow = i + right - j

            if bottomRow >= h:
                break

            let rowBase = bottomRow * w

            if table[rowBase + j] and table[rowBase + right]:
                inc count

        for u in i + 1..min(i + j, h - 1):
            let dr = u - i

            for index in prefix[u * w + j + 1]..rows[u].len - 1:
                let v = rows[u][index]

                let dc = v - j

                if u + dc >= h: break

                if table[(i + dc) * w + j - dr] and table[(u + dc) * w + v - dr]:
                    inc count

echo count