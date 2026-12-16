#!/usr/bin/env perl

use v5.36;

my $room;
my $mode = 0;
my %recursive;
my %tile;
my %index;
my @tile_name;
my $i = 0;
my $width;
my $height;

while (<>) {
  if (/Room "(.)"/) {
    $room = $1;
    $recursive{$room} = [];
    $tile{$room} = [];
    $mode = 0;
    $tile_name[$i] = $1;
    $index{$1} = $i++;
  } elsif (/^$/) {
    $mode++;
  } else {
    chomp;
    my $ref;
    if ($mode == 1) {
      $ref = $recursive{$room};
    } elsif ($mode == 2) {
      $ref = $tile{$room};
    }
    $width = length;
    push @$ref, $_;
  }
}

  printf <<"EOT";
((tiles .
EOT
  print "  (";
for (my $ii = 0; $ii < $i; $ii++) {
  my $name = $tile_name[$ii];
  print "($name . #fx(";
  $height = 1 + $#{$tile{$name}};
  foreach my $line (@{$tile{$name}}) {
    print join(' ', map {sprintf "%3d", ord($_)} (split //, $line));
    print "\n            ";
  }
  print "))\n   ";
}
print <<"EOT";
))
EOT
print "(rooms . (";
for (my $ii = 0; $ii < $i; $ii++) {
  my $name = $tile_name[$ii];
  print "($name . #(";
  foreach my $line (@{$recursive{$name}}) {
    print join(' ', map {sprintf "%s", $_} (split //, $line));
    print "\n                 ";
  }
  print "))\n          ";
}
print <<"EOT";
 ))
 (width . $width)
 (height . $height))
EOT
