# 59-pattern-prerequisite-on-disk
# Test that, as in GNU make, a pattern rule whose prerequisite is a file
# on disk, not mentioned in the makefile, is chosen over an earlier one
# whose prerequisite cannot be found: file.c is created before the
# sub-make runs, %.o: %.cpp comes first, but %.o: %.c is chosen

# ========== TEST RULES ==========
all:
	@echo "/* C source */" > file.c
	@$(MAKE) -s file.o

%.o: %.cpp
	@echo "Compiled from: $<" > $@

%.o: %.c
	@echo "Compiled from: $<" > $@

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
