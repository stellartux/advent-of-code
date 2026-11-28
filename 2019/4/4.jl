part1(input::UnitRange) = count(input) do n
    ds = digits(n)
    ns = zip(ds[begin:end-1], ds[begin+1:end])
    all(a >= b for (a, b) in ns) && any(a == b for (a, b) in ns)
end

part2(input::UnitRange) = count(input) do n
    ds = digits(n)
    ns = zip(ds[begin:end-1], ds[begin+1:end])
    all(a >= b for (a, b) in ns) && any(count(==(d), ds) == 2 for d in unique(ds))
end
