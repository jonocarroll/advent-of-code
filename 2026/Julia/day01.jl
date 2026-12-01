using StatsBase

x = parse.(Int, Base.Flatten(split.(readlines("../R/inst/input01.txt"))))

function solve(x, op)
    counts = sort!(collect(StatsBase.countmap(x)), by=last, rev=true)
    prod(first, op(counts, 3))
end

part1 = solve(x, first)
part2 = solve(x, last)
