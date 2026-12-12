TEST_INPUTS := $(wildcard test*.txt)

test1:
	for t in $(TEST_INPUTS); do \
		echo $$t; \
		./puz1.rkt $$t; \
		echo; \
	done

run1:
	./puz1.rkt input.txt
