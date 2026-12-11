PRE = ./pre.pl

test1: test1.rkt
	./$<

run1: puz1.rkt
	./$<

run2: puz2.rkt
	./$<

test1.rkt: test.txt $(PRE)
	$(PRE) $< > $@
	chmod +x $@

puz1.rkt: input.txt $(PRE)
	$(PRE) $< > $@
	chmod +x $@

puz2.rkt: input.txt $(PRE)
	$(PRE) -target=x $< > $@
	chmod +x $@
