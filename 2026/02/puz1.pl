#!/usr/bin/perl

use v5.36;

my $i = 0;
my %d;

my @pos = split //, 'roygbv';

for (my $i = 0; $i <= $#pos; $i++) {
  my $src = $pos[$i];
  for (my $d = 1; $d <= $#pos + 1; $d++) {
    my $dst = $pos[($i + $d) % ($#pos + 1)];
    $d{$src}{$dst} = $d;
  }
}

foreach my $program (<>) {
  chomp $program;
  my $state = 'r';
  my $D = 0;
  foreach my $move (split //, $program) {
    $D += $d{$state}{$move};
    #warn "$state -> $move = $d{$state}{$move}    [$D]\n";
    $state = $move;
  }
  print "$D\n";
}
