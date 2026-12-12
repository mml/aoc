#!/usr/bin/perl -s

use v5.36;

my %var;

my @lines;
while (<>) {
  chomp;
  push @lines, $_;
  while (s/[A-Z]+//) {
    $var{$&} = 1;
  }
}

my $varcnt = 0;
foreach my $v (sort keys %var) {
  $var{$v} = $varcnt++;
}

my @rows;
foreach (@lines) {
  my @row = (0) x $varcnt;
  my($v,$a,$b,$u,$w);
  if (($v, $a, $b) = /^([A-Z]+) is at (?:(\d+),(\d+))/) {
    $row[$var{$v}] = 1;
    my $n = ($a) . ($b < 0 ? '-' : '+') . abs($b) . 'i';
    push @row, $n;
    push @rows, [@row];
  } elsif (($v,$a,$b,$u) = /^([A-Z]+) is (?:([+-]\d+),([+-]\d+)) from ([A-Z]+)/) {
    $row[$var{$v}] = 1;
    $row[$var{$u}] = -1;
    my $n = ($a) . ($b < 0 ? '-' : '+') . abs($b) . 'i';
    push @row, $n;
    push @rows, [@row];
  } elsif (($v,$u,$w) = /^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)/) {
    $row[$var{$v}] = 2;
    $row[$var{$u}] = -1;
    $row[$var{$w}] = -1;
    push @row, 0;
    push @rows, [@row];
  }
}

print <<EOT;
#!/usr/bin/env racket
#lang racket

; $varcnt variables

(require "puz2.rkt")

(define M
  (vector
EOT

foreach my $row (@rows) {
  print "    (vector @$row)\n";
}
print <<EOT;
  ))

(define V
  (vector
EOT

my @vars = sort { $var{$a} <=> $var{$b} } (keys %var);
foreach my $var (@vars) {
  print qq{    '$var\n};
}
print <<EOT;
  ))

(solve M V)
EOT
