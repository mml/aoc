For this problem, I got to code and use
[inversion lists](https://xlinux.nist.gov/dads/HTML/inversionList.html)
for the first time, although I have tried to use this kind of data
structure before, with difficulty.  This implementation was based on a
good explanation I received from Claude about how they work, including
some examples in Scheme.  So they look fairly Schemish in algorithm
design, but as we know, Perl handles first class functions reasonably
well, so while `Combine()` is a little ugly (it's much tidier in Scheme
with named-let), in general the code came out pretty tight and works well.
