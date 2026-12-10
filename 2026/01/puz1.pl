#!/usr/bin/perl -s

use v5.36;

our $reverse;
my %count;

while (<>) {
  chomp;
  $count{$_}++;
}

our $a;
our $b;
my @sorted_keys = sort {$count{$b} <=> $count{$a}} keys %count;
@sorted_keys = reverse @sorted_keys if $reverse;

my $product = 1;
for (@sorted_keys[0..2]) {
  $product *= $_;
}
print "$product\n";
