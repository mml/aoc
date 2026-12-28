Good grief what a mess this one turned out to be!

The search space for these is just too large, especially for the one with 12
automata.  The space is <code>16<sup>12</sup> = 256TiB</code> if you could
use one byte only.

In the end what I did was A*, and this year I think I properly understand
what A* is!

This still proved trickier than I thought.  First, I needed an admissible
heuristic.  That is, one that **never overestimates**.  This requires you to
do two things:  decide how to reduce the state space (run fewer than 12 in
parallel), and decide how to combine them.  In my code, I could afford to do
BFS on 6 in parallel.  Because the longest path (on the last problem) came
in around 500, I had to use a 16-bit vector at a minimum.

But what I really had trouble seeing was that, while in 1D (1
robot/automaton) the forward and backward neighbor functions are identical.
Once you combine them, the backward neighbor (pred) function is *totally
different*.  And when you're running the BFS to build a PDB (pattern
database) to later use for A*, you need to know the distance **to** the
goal.  So you have to either calculate or pre-build the full predecessor
vector for your gang of 6 automata.  I pre-calculated mine, but that's
almost certainly a waste of time.  Most of the space is not reachable.

So then you have, for every point in an assortment of 6-spaces, the distance
to the goal for those 6 robots in broadcast mode.  As you try to steer the
search in 12-space, you take a 12-tuple of states, and you project each one
down into one of these 6-spaces.  As you do that, you'll be able to find a
max distance to goal.  The 12-space distance to goal must be at least that
many moves, so there's your admissible heuristic.

Everything else in here is an assortment of leftover dead ends and terrible
groping around trying to speed things up.  As is often the case, it ends up
an embarrassment and I tell myself "I'll clean it up once I know what
approach will work", but I won't.  Can't be bothered!

So, here it is in all its ugly glory!
