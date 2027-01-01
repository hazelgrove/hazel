#!/usr/bin/env bash
# After @check, check each permission separately. Constructing a hole does
# not grant permission to inspect an expected type. Test fixtures are free
# to exercise every form. Each entry needs a reason and a current use.
set -euo pipefail
find _build/default/src \( -name '*.cmt' -o -name '*.cmti' \) |
  _build/default/scripts/check_typ.exe |
  awk '
    FILENAME == ARGV[1] {
      if (NF < 3) { print "Missing reason:", $0; bad = 1 }
      n = split($2, kinds, ",")
      for (i = 1; i <= n; i++) allowed[$1, kinds[i]] = 1
      next
    }
    {
      if (!(($1, $2) in allowed)) {
        print $1 ":" $3 ": unexpected Typ use (" $2 ")"
        bad = 1
      }
      seen[$1, $2] = 1
    }
    END {
      for (key in allowed) if (!(key in seen)) {
        split(key, fields, SUBSEP)
        print "Unused Typ permission:", fields[1], fields[2]
        bad = 1
      }
      exit bad
    }
  ' scripts/typ-uses.txt -
