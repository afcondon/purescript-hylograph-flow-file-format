# The flow file. One build at a time: the MBP is short of memory.

HLEDGER ?= $(shell command -v hledger 2>/dev/null || echo "nix run nixpkgs\#hledger --")

.PHONY: build test subjects dump oracle check

build:
	spago build -p hylograph-flow-file-format

# Round trip (400 generated files), JSON, Flow, the law's invariance.
test:
	spago test -p hylograph-flow-file-format

# Write subjects/*.flow from sources/ (energy, cars, journal; the
# reinsurance event is written by hand).
subjects:
	spago run -p hylograph-flow-file-subjects

# Done when 1 to 3 on the four subjects, against their sources.
check:
	spago test -p hylograph-flow-file-subjects

# Re-read sverdrup-unfold's and sverdrup-cars' compiled output into sources/.
dump:
	node scripts/dump-sources.mjs

# hledger's own report on the month, for the journal's oracle.
oracle:
	$(HLEDGER) -f sources/household-2026-03.journal balance --flat --no-total --output-format csv > sources/household-2026-03.balance.csv
	$(HLEDGER) --version > sources/household-2026-03.hledger-version.txt
