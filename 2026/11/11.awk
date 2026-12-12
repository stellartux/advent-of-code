BEGIN { acc = 2026 }
/</ { if (acc >= $NF) next }
/>/ { if (acc <= $NF) next }
$4 == "+" { acc = acc + $5 }
$4 == "-" { acc = $3 - acc }
END { print +acc }
