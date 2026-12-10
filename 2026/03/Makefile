test1:
	for t in test?*.txt; do \
		echo -n "$$t: "; \
		racket -f puz1.rkt $$t; \
	done

puz1:
	racket -f puz1.rkt input.txt

.PHONY: test1 puz1
