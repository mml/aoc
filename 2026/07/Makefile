PRE = ./pre.pl

test1: test1.rkt
	./$<

run1: puz1.rkt
	./$<

test2.rkt: pre2.pl test.txt
	./$+ > $@
	chmod +x $@

input2.rkt: pre2.pl input.txt
	./$+ > $@
	chmod +x $@

test2: test2.rkt
	./$<

run2: input2.rkt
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
