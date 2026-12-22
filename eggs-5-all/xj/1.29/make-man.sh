#!/bin/sh
tmp=$(mktemp)
{ echo % XJ
  echo % Idiomdrottning
  date +%%\ %B\ %Y
  sed -e 1d -e 's/# Usage/# Example/'  -e '/^#/s/.*/\U&/g' -e 's/^##/#/' README
} > $tmp
pandoc -s -f markdown -t man --var section=1 $tmp|gzip -9c > xj.1.gz
rm $tmp
