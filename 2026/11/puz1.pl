#!/usr/bin/perl

use v5.36;

my $acc = shift;

while (<>) {
  chomp;
  if (/ if acc < (\S+)/) {
    next unless $acc < $1;
  }
  if (/ if acc > (\S+)/) {
    next unless $acc > $1;
  }
  if (/= acc \+ (\S+)/) {
    $acc += $1;
    next;
  }
  if (/= (\S+) - acc/) {
    $acc = $1 - $acc;
    next;
  }
  die "??? '$_'";
}

print "$acc\n";
