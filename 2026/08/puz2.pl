#!/usr/bin/perl -s

use v5.36;
use Carp;

our($old, $demo);

my($seed, $start, $len);
if ($#ARGV > 0) {
  ($seed, $start, $len) = @ARGV;
} else {
  while (<>) {
    $seed = $1 if /Seed: (.*)/;
    $start = $1 if /start: (.*)/;
    $len = $1 if /length: (.*)/;
  }
}
die unless defined $len;

my $seedlen = length $seed;

sub triangle($n) {
  return $n*($n+1)/2;
}

sub reverse_triangle($t) {
  return int(sqrt(2*$t+0.25)-0.5);
}

sub char($pos) {
  #warn "char($pos)";
  # If you consider only the generated part of the string (not the initial
  # seed), then starting at step 1...
  # step | from | to (exclusive)
  # -----+------+-----
  # 1    | 0    | 1
  # 2    | 1    | 3
  # 3    | 3    | 6
  # 4    | 6    | 10
  # 5    | 10   | 15
  # n    | T(n) | T(n+1)

  my $n = reverse_triangle($pos);
  #warn "T($pos) >= $n";
  my $from = triangle($n);
  #warn "T($n) = $from";

  # The characters from T(n) to T(n+1) themselves come from (in reverse
  # order, and note the -1 offset for zero indexing here)
  # n-1, n, n+1, n+2, ..., 2n
  
  # So we find out how many characters we are from the the start of this
  # step...
  my $delta = $pos - $from;

  # And we go backwards from the end... backwards from 2n
  return at(2*$n - $delta);
}

sub at($pos) {
  #warn "at($pos)";
  if ($pos < 0) {
    croak "Negative position";
  } elsif ($pos < $seedlen) {
    return substr $seed, $pos, 1;
  } else {
    # subtract out the seedlen
    return char($pos - $seedlen);
  }
}

if ($demo) {
  for (1..11) {
    print "Step $_:\n";
    my $from = triangle($_-1);
    my $to = triangle($_);
    my $len = $to - $from;
    print '!' x $seedlen;
    print ' ' x $from;
    print 'v' x $len;
    print "\n";
    for (my $i = 0; $i < $seedlen+$to; $i++) {
      print at($i);
    }
    print "\n\n";
  }
} else {

  $start += 100000000000000 unless $old;

  for (my $i = 0; $i < $len; ++$i) {
    print at($start + $i - 1);
  }
  print "\n";
}
