BEGIN {
  RS = ";"
  FPAT = "[0-9]+|active|dormant|fading|ready"
  if (!size) size = 360
  print "#define SIZE " size
  print "#include \"15.h\"\n"
  print "void setup(void) {"
}

{ print "    setPlankton(" $1 ", " $2 ", " toupper($3) ");" }

END {
  print "}"
}
