#!/usr/bin/env perl

use v5.38;

use constant ROCK => 1;
use constant PAPER => 2;
use constant SCISSORS => 3;

our %BEATS = (
  ROCK, PAPER,
  PAPER, SCISSORS,
  SCISSORS, ROCK,
);

use constant WIN => 6;
use constant LOSE => 0;
use constant DRAW => 3;


sub rps( $s ) {
  return ROCK if /[AX]/;
  return PAPER if /[BY]/;
  return SCISSORS if /[CZ]/;
}


sub outcome( $them, $us ) {
  return DRAW if $them == $us;
  return WIN if $BEATS{$them} == $us;
  return LOSE;
}

sub score( $them, $us ) {
  return $us + outcome($them, $us);
}

my $tot = 0;
while (<>) {
  my($them, $us) = map rps($_), split;
  $tot += score($them, $us);
}
print "$tot\n";
