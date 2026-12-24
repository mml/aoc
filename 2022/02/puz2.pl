#!/usr/bin/env perl

use v5.38;

use constant ROCK => 0;
use constant PAPER => 1;
use constant SCISSORS => 2;

our %BEATS = (
  ROCK, PAPER,
  PAPER, SCISSORS,
  SCISSORS, ROCK,
);

use constant WIN => 6;
use constant LOSE => 0;
use constant DRAW => 3;

sub rps( $s ) {
  return ROCK if /A/;
  return PAPER if /B/;
  return SCISSORS if /C/;
}

sub wld( $s) {
  return WIN if /Z/;
  return LOSE if /X/;
  return DRAW if /Y/;
}

sub us( $them, $score ) {
  my $us = $them;
  if ($score == WIN) { $us++ };
  if ($score == LOSE) { $us-- };
  $us %= 3;
  return $us;
}

sub outcome( $them, $us ) {
  return DRAW if $them == $us;
  return WIN if $BEATS{$them} == $us;
  return LOSE;
}

sub score( $them, $us ) {
  return 1 + $us + outcome($them, $us);
}

my $tot = 0;
while (<>) {
  my($them, $outcome) = split;
  $them = rps($them);
  $outcome = wld($outcome);
  $tot += score($them, us($them, $outcome));
}
print "$tot\n";
