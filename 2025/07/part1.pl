#!/usr/bin/perl

require 5;
use warnings;
use strict;

$_ = <>;
chomp;
my $width = length;
my @row;
for (my $x = 0; $x < $width; ++$x) {
  $row[$x] = 0;
}
die unless /S/;
$row[$-[0]] = 1;

my $count = 0;
while (<>) {
  chomp;
  SPLIT: while (s/\^/\./) {
    my $x = $-[0];
    next SPLIT unless $row[$x];
    unless ($x-1 < 0) {
      $row[$x-1] = 1;
    }
    unless ($x+1 > $width-1) {
      $row[$x+1] = 1;
    }
    $row[$x] = 0;
    ++$count;
  }
}
print "$count\n";
