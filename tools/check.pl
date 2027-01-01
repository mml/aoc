#!/usr/bin/perl
use v5.36;
use Time::HiRes qw(gettimeofday tv_interval);
use YAML::XS 'LoadFile';

=head1 DESCRIPTION

This reads expected.yaml in the current directory and runs the given
make targets, checking for the expected outputs.  It spawns them in
parallel and tries to print them in a sensible order.

Exits with the number of failures, so 0 means everything's good.

=cut

$| = 1;

my $expected = LoadFile("expected.yaml") or die "expected.yaml: $!";

my $fail = 0;
my $print_count = 0;

our($a,$b);
sub order {
  my($ap, $an) = $a =~ /(\D+)(\d+)/;
  my($bp, $bn) = $b =~ /(\D+)(\d+)/;

  $ap = $ap eq 'test' ? 0 : $ap eq 'puz' ? 1 : $ap eq 'run' ? 1 : 2;
  $bp = $bp eq 'test' ? 0 : $bp eq 'puz' ? 1 : $bp eq 'run' ? 1 : 2;

  return ($an <=> $bn) || ($ap <=> $bp);
}

my @k = sort order keys %$expected;
my %order;
for (my $i = 0; $i <= $#k; $i++) { $order{$k[$i]} = $i }

sub child($write, $k, $v) {
  select $write;
  my $t0 = [gettimeofday];
  open MAKE, "make --no-print-directory $k |" or die "make $k: $!";
  my $last;
  while (<MAKE>) {
    chomp;
    $last = $_;
  }
  close MAKE;
  print tv_interval($t0), "\n";
  if (not defined $last) {
    print "no output\n1\n";
  } elsif ($last ne $v) {
    print "'$last' ne '$v'\n1\n";
  } else {
    print "$k: OK\n0\n";
  }
  close $write;
  exit;
}

my %read;
my %k;
while (my($k, $v) = each %$expected) {
  my($read, $write);
  pipe $read, $write;
  my $pid = fork;
  die "fork: $!" unless defined $pid;
  if ($pid) {
    $k{$pid} = $k;
    $read{$pid} = $read;
    next;
  }
  child($write, $k, $v);
}

my @print;
sub show_in_order {
  LINE: while (1) {
    last LINE unless defined $print[$print_count];
    print $print[$print_count++];
  }
}
while (1) {
  my $pid = wait;
  last if $pid < 1;
  die unless exists $read{$pid};
  my $k = $k{$pid};
  my $et = readline $read{$pid}; chomp $et;
  my $msg = readline $read{$pid}; chomp $msg;
  my $code = readline $read{$pid}; chomp $code;

  $print[$order{$k}] = sprintf "%s (%.3fs)\n", $msg, $et;
  show_in_order();
  $fail += $code;
}

show_in_order();
exit $fail;
