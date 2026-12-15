BEGIN {
  FPAT = "[0-9]+"
}

/disabled/ {
  # part one
  times[$2] = $1

  # part two
  capacity--
  if (capacity <= minCapacity) {
    if (capacity < minCapacity) {
      partTwo = 0
      minCapacity = capacity
    }
    durationStart = $1
  }
}

/enabled/ {
  # part one
  partOne = max($1 - times[$2], partOne)

  # part two
  if (capacity == minCapacity) {
    partTwo = max($1 - durationStart, partTwo)
  }
  capacity++
}

END {
  if (capacity == minCapacity) {
    partTwo = max($1 - durationStart, partTwo)
  }
  print +partOne
  print +partTwo
}

function max(a, b) {
  return a > b ? a : b
}
