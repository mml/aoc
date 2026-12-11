#!/usr/bin/perl

use v5.36;

my($seed, $start, $len) = @ARGV or die;

my $step = 1;
while (length $seed < $start + $len) {
  $seed .= scalar reverse (substr $seed, $step-1, $step);
  $step++;
}
print substr($seed, $start-1, $len), "\n";
