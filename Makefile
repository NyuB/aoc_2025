default: fmt build test

test:
	dune test
test-promote:
	dune test --auto-promote
build:
	dune build
fmt:
	-dune fmt

day-2025-%:
	touch aoc_2025_$*.ml
	dune exec ./daily_template.exe 2025 $*
day-2026-%:
	touch aoc_2026_$*.ml
	dune exec ./daily_template.exe 2026 $*