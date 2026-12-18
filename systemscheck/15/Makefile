%: %.c 15.h
	cc -O3 -o $@ $<

example.c: example.txt
	awk -f transform.awk -v size=36 $< >$@

input.c: input.txt
	awk -f transform.awk -v size=360 $< >$@
