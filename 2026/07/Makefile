PRE = ./pre.pl

test1: test1.rkt
	./$<

run1: puz1.rkt
	./$<

test1.rkt: test.txt $(PRE)
	$(PRE) $< > $@
	chmod +x $@

puz1.rkt: input.txt $(PRE)
	$(PRE) $< > $@
	chmod +x $@
