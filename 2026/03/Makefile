test1:
	for t in test?*.txt; do \
		echo -n "$$t: "; \
		racket -f puz1.rkt $$t; \
	done

puz1:
	racket -f puz1.rkt input.txt

test2:
	for t in test2*; do \
		echo -n "$$t: "; \
		racket -f puz2.rkt $$t; \
	done

puz2:
	racket -f puz2.rkt input.txt

.PHONY: test1 puz1 test2 puz2
