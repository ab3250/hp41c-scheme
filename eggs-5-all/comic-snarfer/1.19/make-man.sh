#!/bin/sh
tmp=$(mktemp)
{ echo % COMIC SNARFER
  echo % Idiomdrottning
  date +%%\ %B\ %Y
  echo \# SYNOPSIS
  sed -e 1d -e '/^## Installation/,$d' -e 4a' # DESCRIPTION\n' README
} > $tmp
pandoc -s -f markdown -t man --var section=1 $tmp|gzip -9c > comic-snarfer.1.gz
rm $tmp
