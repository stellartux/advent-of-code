#!/usr/bin/env julia
# usage: julia 11.jl [FILENAME]
# https://adventofcode.com/2026/day/11

module AOC2026Day11

abstract type Instr end

"acc = acc + value"
struct Plus <: Instr
    value::Int
end

"acc = value - acc"
struct Minus <: Instr
    value::Int
end

"if acc < value"
struct IfLess <: Instr
    value::Int
    instr::Union{Plus,Minus}
end

"if acc > value"
struct IfGreater <: Instr
    value::Int
    instr::Union{Plus,Minus}
end

function Instr(s::AbstractString)
    m = match(r"^acc = (\S+) ([-+]) (\S+)(?: if acc ([<>]) (-?\d+))?$", s)
    instr = m[2] == "+" ? Plus(parse(Int, m[3])) : Minus(parse(Int, m[1]))
    if isnothing(m[4])
        instr
    elseif m[4] == "<"
        IfLess(parse(Int, m[5]), instr)
    else
        IfGreater(parse(Int, m[5]), instr)
    end
end

load(file::AbstractString) = Instr.(eachline(file))

interpret(acc::Int, plus::Plus) = acc + plus.value
interpret(acc::Int, minus::Minus) = minus.value - acc
interpret(acc::Int, ifless::IfLess) =
    acc < ifless.value ? interpret(acc, ifless.instr) : acc
interpret(acc::Int, ifgreater::IfGreater) =
    acc > ifgreater.value ? interpret(acc, ifgreater.instr) : acc

partone(input::Vector{Instr}) = foldl(interpret, input; init=2026)

if abspath(PROGRAM_FILE) == @__FILE__
    input = load(get(ARGS, 1, joinpath(@__DIR__, "input.txt")))
    println(partone(input))
    # @time println(parttwo(input))
elseif isinteractive()
    using REPL
    REPL.activate(AOC2026Day11)
end

end # module
