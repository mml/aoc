A tile is really 4 nodes, corresponding to its 4 ports, each connected
by certain known weights, which we compute using the BFS search.  Thus
at, say, the western edge of a room, we enter on the western port of
some tile.  Its eastern neighbor is its eastern port, and that node's
eastern neighbor is the W edge of the next tile (distance 1).

So a level 1 room has <code>4n<sup>2</sup></code> nodes, or can be
thought of as `2n` wide by `2n` tall.  Such a room is more
complicated.  It has `4n` ports (`n` on each side).  At this point,
perhaps the notion of thinking about this like a grid ceases to make
sense.  It's just `4n` ports, all connected to each other by weights,
and those ports also defining how it connects to neighbors the next
level up.

A level 2 room is bigger.  Each side has <code>n<sup>2</sup></code>
ports.  But the problem makes it clear:  we're headed for
<code>n<sup>10</sup></code> on each side.  That's `9,765,625` per side
in the example, or `6,131,066,257,801` for the real problem.  But we
actually want to calculate values for the next level down.
<code>Choose2(4*19<sup>9</sup>) > 2<sup>80</sup></code>. The full set
of possibilities is too huge to consider.

What if we grow these things like a seed.  Like, take

```
92tt9
2929t
TTt2T
ttt29
99t9t
```

We know that `t` is 

```
##.##
##..#
..#..
#..##
##.##
```

and has weights `(t [N<->E 5] [S<->W 5])`.  So we can grow that into

```
929
Tt2
tt2
```

```
 |  |  |
-9--2--9-
 |  |  |
 |  |  |
-T--t--2-
 |  |  |
 |  |  |
-t--t--2-
 |  |  |
```

That expands to

```
 |  |  |
-9--2--9-
 |  |  |
 |  |  |
-T--t--2-
 |  |  |
 |  |  |
-t--t--2-
 |  |  |
```

Using these weights, we can simplify.

```
(2 [N<->W 5] [E<->S 5])
(9)
(T [N<->E 5] [N<->S 7] [N<->W 9] [E<->S 5] [E<->W 7] [S<->W 5])
(t [N<->E 5] [S<->W 5])[
```

And we get.

```
        
 9  2  9 
        
        
-T--t  2-
 |  |  |
 |  |  |
-t--t--2-
 |  |  |
```

But I just don't see it getting that simple.  I dunno.  Maybe these
will all simplify to a graph with only a few entries and exits?
