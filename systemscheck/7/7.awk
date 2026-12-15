BEGIN {
  FPAT = "[0-9]+|[a-z][a-z][a-z]"
}

{
  efficiency = int(100 * $NF / $(NF - 1))
  if (efficiency < 97) {
    total += efficiency
    subtotals[$2] += efficiency
    subtotals[$3] += efficiency
    subtotals[$4] += efficiency
  }

}

END {
  print +total
  for (key in subtotals) {
    if (subtotals[key] > maxdamage) {
      maxdamage = subtotals[key]
    }
  }
  print +maxdamage
}
