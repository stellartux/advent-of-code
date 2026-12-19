#!/bin/awk
BEGIN {
  FS = "[:,]? "
  sue["akitas"] = 0
  sue["cars"] = 2
  sue["cats"] = 7
  sue["children"] = 3
  sue["goldfish"] = 5
  sue["perfumes"] = 1
  sue["pomeranians"] = 3
  sue["samoyeds"] = 2
  sue["trees"] = 3
  sue["vizslas"] = 0
}

!partOne || !partTwo {
  isSue1 = 1
  isSue2 = 1
  for (i = 3; i < NF && (isSue1 || isSue2); i += 2) {
    key = $i
    val = $(i+1)
    if (key == "cats" || key == "trees") {
      isSue2 *= sue[key] < val
    } else if (key == "goldfish" || key == "pomeranians") {
      isSue2 *= sue[key] > val
    } else {
      isSue2 *= sue[key] == val
    }
    isSue1 *= sue[key] == val
  }
  if (isSue1) partOne = $2
  if (isSue2) partTwo = $2
}

END {
  print +partOne
  print +partTwo
}
