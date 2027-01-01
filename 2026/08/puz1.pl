#!/usr/bin/perl

use v5.36;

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

my $step = 1;
while (length $seed < $start + $len) {
  $seed .= scalar reverse (substr $seed, $step-1, $step);
  $step++;
}
print substr($seed, $start-1, $len), "\n";
