#!/usr/bin/env perl

use v5.38;

my $tot = 0;

my $code = '';
while (<>) {
  chomp;
  $code .= $_;
}

{
  local $_ = $code;
  my @ch = split //;
  my $n;
  LENGTH: for ($n = 1; $n <= length; ++$n) {
    my @pos;
    CHAR: for (my $i = 0; $i < length; ++$i) {
      next CHAR if $ch[$i] eq '?';
      my $imodn = $i % $n;
      if (not defined $pos[$imodn]) {
        $pos[$imodn] = $ch[$i];
      }
      if ($pos[$imodn] eq $ch[$i]) {
        next CHAR;
      }
      next LENGTH;
    }
    last LENGTH;
  }
  #print "$_ $n\n";
  $tot += $n;
}

print "$tot\n";
