#!/bin/bash

cat ../R/inst/input01.txt | sort | uniq -c | sort | tail -n 3 | awk '{print $2}' | paste -sd '*' - | bc
cat ../R/inst/input01.txt | sort | uniq -c | sort | head -n 3 | awk '{print $2}' | paste -sd '*' - | bc
