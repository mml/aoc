#!/usr/bin/perl

use v5.36;

$| = 1;

my $acc = shift;
my @cmds;

while (<>) {
  chomp;
  push @cmds, $_;
}

@cmds = reverse @cmds;

sub Shift($s, $k) { [map $_+$k, @$s] }
sub MinusFrom($s, $k) {
  my @r = reverse map $k-$_+1, @$s;
  unless ($#r % 2) { # odd number of entries... open interval at end
    unshift @r, "-inf";
  }
  return [@r];
}

sub Complement($s) {
  my @r = @$s;
  if ($r[0] == "-inf") {
    shift @r;
  } else {
    push @r, "-inf";
  }
  return [@r];
}

# $f->(false, false) must return false
sub Combine($f, $as, $bs) {
  my @result;
  my $in_a = 0;
  my $in_b = 0;
  my $in = 0;

  my $i = 0;
  my $j = 0;
  while (1) {
    my $a = $i > $#$as ? 'END' : $as->[$i];
    my $b = $j > $#$bs ? 'END' : $bs->[$j];
    last if $a eq 'END' and $b eq 'END';

    my $c;
    if ($a eq 'END') {
      $c = $b;
    } elsif ($b eq 'END') {
      $c = $a;
    }
    $c //= $b < $a ? $b : $a;

    my $a_match = $a eq $c;
    my $b_match = $b eq $c;

    my $new_in_a = $a_match ^ $in_a;
    my $new_in_b = $b_match ^ $in_b;
    my $new_in   = $f->($new_in_a, $new_in_b);

    if ($in != $new_in) {
      push @result, $c;
    }
    ++$i if $a_match;
    ++$j if $b_match;
    $in_a = $new_in_a;
    $in_b = $new_in_b;
    $in   = $new_in;
  }

  my $r =  [@result];
  return $r;
}

sub Contains($s, $x) {
  my $in = 0;
  foreach my $c (@$s) {
    last if ($x < $c);
    $in ^= 1;
  }
  return $in;
}

sub EQ($n) { [$n, $n+1] }
sub LT($n) { ["-inf", $n] }
sub GE($n) { [$n] }
sub LE($n) { LT($n+1) }
sub GT($n) { GE($n+1) }

sub Union($a, $b)       { Combine( sub($p, $q) { $p or $q }, $a, $b ) }
sub Intersect($a, $b)   { Combine( sub($p, $q) { $p and $q }, $a, $b ) }
sub Difference($a, $b)  { Combine( sub($p, $q) { $p and (not $q) }, $a, $b ) }

sub Show($s) {
  my @intervals;

  foreach (my $i = 0; $i <= $#$s; $i++) {
    my $start = $s->[$i];
    my $j = ++$i;
    my $end = $j <= $#$s ? $s->[$j] : "inf";
    if ($end-1 == $start) {
      push @intervals, $start;
    } else {
      push @intervals, sprintf "[%s, %s)", $start, $end;
    }
  }

  print STDOUT join(' ', @intervals);
}

sub Count($s) {
  if ($s->[0] eq "-inf") { return "inf" }
  my $n = 0;
  for (my $i = 0; $i <= $#$s; $i++) {
    my $start = $s->[$i];
    my $j = ++$i;
    if ($j > $#$s) { return "inf" }
    $n += $s->[$j] - $start;
  }
  return $n;
}

my @inv = @{EQ($acc)};
foreach (@cmds) {
  my $effected;
  my $match;
  my $unmatched;

  if (/= acc \+ (\S+)/) {
    $effected = Shift(\@inv, -$1);
  } elsif (/= (\S+) - acc/) {
    $effected = MinusFrom(\@inv, $1);
  }

  if (/if acc < (\S+)/) {
    $unmatched = Intersect(\@inv, GE($1));
    $match = LT($1);
  } elsif (/if acc > (\S+)/) {
    $unmatched = Intersect(\@inv, LE($1));
    $match = GT($1);
  }

  if (defined $match) {
    $effected = Intersect($effected, $match);
    @inv = @{ Union($effected, $unmatched) };
  } else {
    @inv = @$effected;
  }

  printf "%-60.60s %d\n", $_, Count(\@inv);
  exit 1 unless @inv;
}
print Count(\@inv), "\n";
