# 61-suffix-rule-stem-variable
# Test that $* keeps its meaning in a suffix rule (the target name minus
# its suffix) when pattern rules are used in the same makefile, where it
# is the stem: file.out is made by the .in.out suffix rule, then
# p-file.res by the pattern rule p-%.res: %.out

# ========== TEST RULES ==========
.SUFFIXES: .in .out

all: p-file.res

.in.out:
	@echo "suffix=$*" > $@

p-%.res: %.out
	@cat $< > $@
	@echo "pattern=$*" >> $@

# ========== INPUT FILES ==========
file.in:
	@echo "input" > $@

# ========== VALIDATION RULES ==========
test:
	@if [ -f p-file.res ] && grep -qx "suffix=file" p-file.res && \
	    grep -qx "pattern=file" p-file.res; then \
		echo "[OK]"; \
		exit 0; \
	fi; \
	echo "[KO]"; \
	exit 1

clean:
	@rm -rf `ls | grep -v -e Makefile -e KNOWN_FAILURE`
