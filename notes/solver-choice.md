# Which solver scores a graph by default

Why `algo = "auto"` takes PRPACK only for small graphs, and where the size limit
in `.prpack_comes_back()` comes from. Measured on 2026-12-26 with igraph 2.3.4 and
R 4.6 on x86-64, on made-up graphs, each run in its own process with a time
limit (#73).

## What goes wrong in PRPACK

PRPACK works through the groups of pages that link to each other in a circle.
It repeats a group until its error is below
`1e-10 * (1 - damping) * pages in the group / pages in the graph`, with no
limit on the rounds and no check for Ctrl-C. The sum it compares carries
rounding errors in proportion to the score of the group. When a small group
holds much of the score, the graph is large and `damping` is near 1, that error
stays above the limit, and the loop never ends.

One rounding step of the whole score equals the limit at about
`4.5e5 * (1 - damping)^2` pages, so the risk begins somewhere above that size.

## Where it begins

5,460 runs: 13 shapes of graph (a closed group of 1, 2, 3, 4 or 12 pages, random
links, a chain with links home, rings, islands, a sink for noindex pages, a
start on three pages, weights from 1e-6 to 1e6), 5 values of `damping` and 12
random graphs of each. Sizes are multiples of the size above. A run counts as
stalled after 6 seconds, or 25 from 100,000 pages up. The slowest of the others
took 1.3 seconds.

| Size, in units of `4.5e5 * (1 - damping)^2` | Runs | Stalled |
| --- | --- | --- |
| 1/4 to 8 | 3,900 | 0 |
| 16 | 780 | 2 |
| 32 | 780 | 7 |

The smallest graphs that stalled had 162,130 pages at 0.85, 36,029 at 0.95 and
1,441 at 0.99. In each, one to four pages that link only to each other hold much
of the score.

The limit in the package is `4e5 * (1 - damping)^2`, an eighteenth of the
smallest size that stalled: 9,000 pages at 0.85, 1,000 at 0.95. Below 128 pages
PRPACK solves the equations directly and can't stall.

Large sites meet it at the default damping of 0.85 too. Of 178 graphs of 0.5, 1
and 2 million pages, 17 stalled for the 60 seconds they had. All 17 had a closed
group of 1, 4 or 12 pages. The slowest of the others took 23 seconds.

## Why ARPACK has a limit too

ARPACK scored 27 shapes of graph with 500 and 5,000 pages at five dampings from
0.85 to 0.9999, 272 runs with two larger ones. The error is the most by which all
scores together can be off.

- Up to 0.95, 109 of 110 answers were right to 3e-12. The other one, 71 separate
  rings, had scores such as -3e11, without a warning.
- From 0.99 up, 11 answers were as wrong as that, also without a warning: on
  rings, islands, a chain with links both ways and separate communities.
- On a chain or a ring of 5,000 pages it started over hundreds of times or
  more. At 0.99 a chain took 52 seconds, and a ring with one link across was not
  done after 90. A power iteration needed 0.7 and 2.2 seconds.

So the package checks each answer with one step of the walk, and goes on from
there step by step until the error is below 1e-10. ARPACK may start over 30
times. Up to 0.95, only chains and rings needed more than 29 restarts. The ring
of 5,000 pages now takes 1.8 seconds at 0.99.

Step by step, the error shrinks by `damping` at least with each round. That is
about 2,000 rounds at 0.99 for the slowest graphs and 20,000 at 0.999. The package
gives up with an error after 10,000. The 13 graphs that needed the most rounds
show where that is: at 0.99 all scores came out, and at 0.999 long chains, rings
and separate communities, 6 of the 13, ended with the error.
