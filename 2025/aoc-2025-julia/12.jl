sections = split(strip(read("input/12.txt", String)), "\n\n")

solution = count(eachsplit(sections[end], "\n")) do line
    w, h, shapecounts... = parse.(Int, split(line, !isdigit, keepempty=false))
    (w*h) >= sum(shapecounts * 3 * 3)
end

println("Part 1: $solution")
