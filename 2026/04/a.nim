var t = 0

for line in lines "input":
    block current_line:
        for w in 1..line.len:
            block current_run:
                for i in 0..w - 1:
                    var v = line[i]

                    var j = i

                    while true:
                        j += w

                        if j >= line.len:
                            break

                        if line[j] == '?':
                            continue
                        elif v == '?':
                            v = line[j]
                        elif v != line[j]:
                            break current_run

                t += w
                break current_line

echo t