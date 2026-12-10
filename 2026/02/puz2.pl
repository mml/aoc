#!/usr/bin/perl

use v5.36;

my $i = 0;
my %d;

my @pos = split //, 'roygbv';

sub n($c) {
  if ($c eq 'r') { 0 }
  elsif ($c eq 'o') { 1 }
  elsif ($c eq 'y') { 2 }
  elsif ($c eq 'g') { 3 }
  elsif ($c eq 'b') { 4 }
  elsif ($c eq 'v') { 5 }
  else { die }
}

for (my $i = 0; $i <= $#pos; $i++) {
  my $src = $pos[$i];
  for (my $d = 1; $d <= $#pos + 1; $d++) {
    my $dst = $pos[($i + $d) % ($#pos + 1)];
    $d{$src}{$dst} = $d;
  }
}

foreach my $program (<>) {
  chomp $program;
  print "'$program'\n";
  my @count;
  my @seen;
  $count[0]++;
  $seen[0] = 1; # Count the initial 'r'
  foreach my $move (split //, $program) {
    my $n = n($move);
    $count[$n]++;
    $seen[$n] = 1;
  }

  my $D = 0;
  # 6 * N-1 for each letter
  for (my $i = 0; $i <= $#pos; ++$i) {
    next unless $seen[$i] // 0;
    $D += ($#pos+1) * ($count[$i]-1);
  }

  # Then just score the transitions present
  for (my $i = 0; $i <= $#pos; ++$i) {
    TRANS: 
    for (my $j = ($i - 1) % ($#pos + 1)
      ; $j != $i
      ; $j = ($j - 1) % ($#pos + 1))
    {
      if ($seen[$j]) {
        my $src = $pos[$i];
        my $dst = $pos[$j];
        my $d = $d{$src}{$dst};
        print "'$pos[$i] -> $pos[$j] = $d\n";
        $D += $d;
        $seen[$i] = 0;
        $seen[$j] = 0;
        $i = $j;
        goto TRANS;
      }
    }
  }

  print "$D\n";
}
