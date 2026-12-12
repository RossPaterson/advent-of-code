# Notes on each day's solutions

I have added difficulty ratings based on how long I took to solve each
puzzle.  There were more challenging puzzles than last year, but none
quite as hard as day 10 of last year.  The most fun were days 8 and 9.

## [Day 1: Dusty Shed](https://adventofcode.com/2026/day/1) \*

Two variants on a simple list manipulation makes an easy start.

## [Day 2: Fulminating Farmland](https://adventofcode.com/2026/day/2) \*

More list manipulation, but a step up from the previous day, with a
few abstraction steps yielding efficient implementations of both parts
(though a direct implementation of the description would probably have
been feasible).

As pointed out on Reddit, a near-trivial implementation solves the second
part when all colours are present (as in the puzzle input, but not all
the examples).

## [Day 3: Foggy Forest](https://adventofcode.com/2026/day/3) \*

This puzzle was a neat little bit of two-dimensional geometry.  There are
faster approaches, particularly for the second part, but a naive exhaustive
search was fast enough.

## [Day 4: Perilous Pier](https://adventofcode.com/2026/day/4) \*

This puzzle could be solved with a neat combination of bulk list
operations.  The second part is a trivial variation on the first.

## [Day 5: Rhythmic Factory](https://adventofcode.com/2026/day/5) \*

After a bit of tedious parsing and recipe-following, this reduces to a
graph traversal.  With that view, the second part is a minor variation
on the first.

## [Day 6: Obscured Airfield](https://adventofcode.com/2026/day/6) \*\*

This was the most difficult so far, a novel puzzle in which the input
describes an undirected graph representing a grid.  It is possible to
do the first part directly on the graph, but the second seems to require
the unravelling of the grid suggested in the description.  A wide variety
of approaches can be used.

As pointed out on Reddit, it is also possible to solve the second part
directly on the graph, with a bit of Manhattan geometry.

## [Day 7: Lava Flows](https://adventofcode.com/2026/day/7) \*\*\*

This was the hardest puzzle so far this year.  The description suggests
treating the instructions as unidirectional definitions, but this fails
for the second part.

## [Day 8: Word Pass](https://adventofcode.com/2026/day/8) \*\*

The first part is fairly straightforward and sets the scene, but the same
approach will obviously be infeasible for the second part.  Some fiddly
calculation is required, but yields a very fast solution.

## [Day 9: Peaceful Parlor](https://adventofcode.com/2026/day/9) \*\*\*

This inference problem was quite a challenge.  The first part can be done
by implementing the two inference rules given in the description, but the
second requires the discovery and implementation of a third rule.

## [Day 10: Icy Expanse](https://adventofcode.com/2026/day/10) \*\*

The description does not state a simplifying important property that is
shared by the sample and actual inputs, and even contains a red herring.

The first part is a routine maze solver.  Adapting that idea to the
second part yields an implementation that works for test input, but
is infeasible on the huge actual input.  A standard pathfinding
algorithm is needed.  A simple heuristic gives an example in a few
minutes.  An improved one cuts that to seconds.

## [Day 11: Sprawling Warehouse](https://adventofcode.com/2026/day/11) \*\*\*

The first part is fairly straighforward and sets the scene.  For the second
part we have to reverse the computation.  A direct implementation works
for the test input, but will clearly be infeasible on the puzzle input,
which has more than 80 branchings.  The puzzle input must have special
behaviour that will simplify things, and monitoring the simple reverse
implementation reveals what it is.

## [Day 12: Unfathomable Workshop](https://adventofcode.com/2026/day/12) \*\*\*

Again it is clear that this will be infeasible unless the puzzle input
has special properties.  Even so, it is necessary to assemble several
pieces to create a solution.
