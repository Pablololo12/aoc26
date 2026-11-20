.PHONY: all day repl

# Run every day and print the times.
all:
	clj -M -m aoc.all

# Run one day. Usage: make day N=3
day:
ifndef N
	$(error Usage: make day N=3)
endif
	clj -M -e "(require 'aoc.day$(D).sol) (println (aoc.day$(D).sol/solve)) (shutdown-agents)"

# Start an nREPL server.
repl:
	clj -M:repl

D = $(shell printf '%02d' $(N))
