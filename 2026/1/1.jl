#!/usr/bin/env julia
# usage: julia 1.jl [FILENAME]
# https://adventofcode.com/2026/day/1

module AOC2026Day1

function load(file::AbstractString)
    first.(sort(collect(foldl(parse.(Int, eachline(file)); init=Dict{Int,Int}()) do d, id
            setindex!(d, get(d, id, 0) + 1, id)
            d
        end); by=last, rev=true))
end

partone(input) = prod(input[1:3])
parttwo(input) = prod(input[end-2:end])

if abspath(PROGRAM_FILE) == @__FILE__
    input = load(get(ARGS, 1, joinpath(@__DIR__, "input.txt")))
    println(partone(input))
    println(parttwo(input))
elseif isinteractive()
    using REPL
    REPL.activate(AOC2026Day1)
end

end # module
