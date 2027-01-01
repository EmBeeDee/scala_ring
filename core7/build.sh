#!/bin/sh
# Builds the C++ searches beside their sources.
cd "$(dirname "$0")/search" || exit 1
for f in linked-blocks/*.cpp whole-courses/*.cpp; do
  c++ -O3 -march=native -std=c++17 -w -o "${f%.cpp}" "$f" &
done
wait
