The idea here is simple but the execution is ugly as hell.  Problem
described [here](https://adventofcode.com/2026/day/12).

I use the terms 'tile' for the "mundane" map and 'room' for the "recursive"
map.

By inspection, each tile has only one opening on each of its four sides.  So
it can be thought of as a network of 4 nodes (N E S W) possibly connected by
a weight that's calculated using BFS from each of the 4 sides.

In a frisson of premature optimization, I store these 6 pairwise weights in
an fxvector, using (most-positive-fixnum) for when no path exists.

One level above this, is the 1st recursive deployment.  Here we reduce each
"room" to a network of 4*n (where n is the length of each side of the
tiles... 5 in the example and 19 in the full problem) vertices.  The
connection between each of these is specified by all the tile networks we
computed via BFS, plus a cost of 1 when we go from the edge of one tile to
the edge of another.

At all the subsequent levels, it gets trickier.  Each tile here **sort of**
be conceptualized as still having 4*n "ports", but unlike the 1st 2 levels,
each port here really represents n possible ports at the next lower level.
We can find the lowest cost path between any pair of these ports, but we
don't know for sure if that path is sensible at the very bottom of the
tower, because we are summarizing as (min of 5) or (min of 19) at each
level, and there are 8 such levels!

I was all ready to use this as a lower bound to drive A*, but I didn't have
to.  It turns out that the shortest theoretical path computed in this way is
also the shortest path.

The code here is an utter, terrible mess, and the types have names that are
not used consistently and poorly documented.  Most of the time this took me
involved reasoning correctly about levels of self-similarity, a problem
which could probably be solved extremely well with an OO approach and/or
having distinguished types of integers (as in, e.g., Haskell, where you'd
pay no penalty for tagging some integers as "Child port number" and others
as "Parent port number", or even having the level be a part of the type.

I thought about doing it over in OO style (which really does seem like a
fit) but once I got the right answer I couldn't imagine continuing.

This is, IMO, an instructive problem in how self-similarity, which is the
only reason this problem is tractable, can also create mind-bending
confusion when you're programming at too low a level.

That said, if I'd started doing this in C from the start, I'd probably just
have declared one huge static array indexed into 8 layers, not memoized
anything, and perhaps been less confused.
