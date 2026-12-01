#!/bin/sh
# usage: sh 1.sh FILENAME
set -eu

if [ $# -ne 1 ]; then
    echo "usage: sh 1.sh FILENAME" >&2
    exit 1
elif [ ! -r "$1" ]; then
    echo "File not found." >&2
    exit 1
fi

input=$(sort -n "$1" | uniq -c | sort -n)

product="
BEGIN { result = 1 }
{ result *= \$2 }
END { print result }
"

echo "$input" | head -n 3 | awk "$product"
echo "$input" | tail -n 3 | awk "$product"
