# 60-pattern-rule-missing-plain-prerequisite
# Test that, as in GNU make, a pattern rule is skipped when one of its
# prerequisites without '%' cannot be found: %.o: %.c missing.h comes
# first, but missing.h does not exist, so %.o: %.c is chosen

# ========== TEST RULES ==========
all: file.o

%.o: %.c missing.h
	@echo "Compiled with: missing.h" > $@

%.o: %.c
	@echo "Compiled from: $<" > $@

# ========== INPUT FILES ==========
file.c:
	@echo "/* C source */" > $@

# ========== VALIDATION RULES ==========
test:
	@if [ -f file.o ] && grep -q "Compiled from: file.c" file.o; then \
		echo "[OK]"; \
		exit 0; \
	fi; \
	echo "[KO]"; \
	exit 1

clean:
	@rm -rf `ls | grep -v -e Makefile -e KNOWN_FAILURE`
