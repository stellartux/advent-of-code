#!/usr/bin/env julia
# https://systemscheck.dev/missions/13

function load(file::AbstractString)
    Set(
        CartesianIndex(Tuple(parse.(Int, split(chunk, ","))))
        for chunk = split(readline(file), ":")
    )
end

function neighbours8(xy::CartesianIndex{2})
    xy .+ CartesianIndex.((
        (-1, -1), (0, -1), (1, -1),
        (-1, 0), (1, 0),
        (-1, +1), (0, +1), (1, +1),
    ))
end

function partone(points::Set{CartesianIndex{2}})
    points = copy(points)
    result = 0
    for point in points
        delete!(points, point)
        result += 1
        queue = [point]
        while !isempty(queue)
            newqueue = empty(queue)
            for here in queue
                for there in neighbours8(here)
                    if there in points
                        delete!(points, there)
                        push!(newqueue, there)
                    end
                end
            end
            queue = newqueue
        end
    end
    result
end

function neighbours4(xy::CartesianIndex{2})
    xy .+ CartesianIndex.([(0, -1), (-1, 0), (1, 0), (0, 1)])
end

parttwo(points::Set{CartesianIndex{2}}) =
    sum(points) do point
        count(∉(points), neighbours4(point))
    end
