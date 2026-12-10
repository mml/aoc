#!/usr/bin/perl

use v5.36;

my %count;

while (<>) {
  chomp;
  $count{$_}++;
}

our $a;
our $b;
my @sorted_keys = sort {$count{$b} <=> $count{$a}} keys %count;

my $product = 1;
for (@sorted_keys[0..2]) {
  $product *= $_;
}
print "$product\n";
