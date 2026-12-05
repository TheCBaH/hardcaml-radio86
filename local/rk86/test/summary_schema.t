The one shape of a published summary.

  $ check=$PWD/../../scripts/summary-check.sh
  $ export SUMMARY_CHECKER=$PWD/../../../observatory/rk86/summary/rk86_summary_check.exe
  $ summary() { rm -rf out && mkdir -p out/rk86/summary && cat > out/rk86/summary/${1:-boot}.json && $check out; }

No summaries at all, and a good one, which is rewritten as parsed:

  $ $check empty
  summary-check: 0 summaries
  $ summary <<'END'
  > { "ranges": [ { "last": 30207, "first": 0 }, { "first": 30416, "last": 32755 } ],
  >   "case": "boot", "match": false,
  >   "counts": { "frames": 2.0, "fetches": 1e15 } }
  > END
  summary-check: 1 summaries
  $ cat out/rk86/summary/boot.json
  {"case":"boot","counts":{"fetches":1000000000000000,"frames":2},"match":false,"ranges":[{"first":0,"last":30207},{"first":30416,"last":32755}]}

A rejected file is named, never quoted:

  $ bad() { echo "$1" | summary > log 2>&1 && echo "accepted: $1" || cat log; }
  $ bad '{"case":"boot","ranges":[],"match":true,"counts":{},"screen":"x"}'
  summary-check: boot.json: not a summary
  summary-check: the check failed

The rest is rejected the same way. An extra field in a range, and a repeated one anywhere, however its name
is written:

  $ rejected() { for s; do echo "$s" | summary > log 2>&1 && echo "accepted: $s"; grep -q 'boot.json: not a summary' log || cat log; done; }
  $ rejected '{"case":"boot","ranges":[{"first":0,"last":1,"data":"x"}],"match":true,"counts":{}}' \
  >   '{"case":"free text","case":"boot","ranges":[],"match":true,"counts":{}}' \
  >   '{"case":"boot","case":"boot","ranges":[],"match":true,"counts":{}}' \
  >   '{"case":"boot","ranges":[{"first":0,"first":0,"last":1}],"match":true,"counts":{}}' \
  >   '{"case":"boot","ranges":[],"match":true,"counts":{"n":1,"n":1}}'

A missing field, free text, and a value of another type:

  $ rejected '{"case":"boot","ranges":[],"match":true}' \
  >   '{"case":"Boot reached","ranges":[],"match":true,"counts":{}}' \
  >   '{"case":"boot","ranges":[],"match":"yes","counts":{}}' \
  >   '{"case":"boot","ranges":[],"match":true,"counts":{"n":"1"}}' \
  >   '{"case":"boot","ranges":[],"match":true,"counts":{"n":null}}' \
  >   '{"case":"boot","ranges":[{"first":"0","last":1}],"match":true,"counts":{}}' \
  >   '[]'

A count that is no natural number up to 1e15, a name that is none, and a range that is none:

  $ rejected '{"case":"boot","ranges":[],"match":true,"counts":{"n":1.5}}' \
  >   '{"case":"boot","ranges":[],"match":true,"counts":{"n":-1}}' \
  >   '{"case":"boot","ranges":[],"match":true,"counts":{"n":1000000000000001}}' \
  >   '{"case":"boot","ranges":[],"match":true,"counts":{"n":1e300}}' \
  >   '{"case":"boot","ranges":[],"match":true,"counts":{"a b":1}}' \
  >   '{"case":"boot","ranges":[{"first":2,"last":1}],"match":true,"counts":{}}' \
  >   '{"case":"boot","ranges":[{"first":0,"last":65536}],"match":true,"counts":{}}'

Names have at most 40 characters, and there are at most 16 ranges and 16 counts:

  $ list() { seq $1 | sed "$2" | paste -sd, -; }
  $ shape() { printf '{"case":"%s","ranges":[%s],"match":true,"counts":{%s}}' "$1" "$2" "$3"; }
  $ long=$(printf 'c%039d' 0) ranges=$(list 16 's/.*/{"first":0,"last":&}/') counts=$(list 16 's/.*/"n&":&/')
  $ shape $long "$ranges" "$counts" | summary
  summary-check: 1 summaries
  $ rejected "$(shape ${long}0 '' '')" "$(shape boot "$ranges,{\"first\":0,\"last\":0}" '')" \
  >   "$(shape boot '' "$counts,\"m\":0")"

One document, no more and no less:

  $ rejected '{"case":"boot","ranges":[],"match":true,"counts":{}} {}' ''

The file's name is published too, and a link is not followed:

  $ echo '{"case":"boot","ranges":[],"match":true,"counts":{}}' | summary 'A screen'
  summary-check: A screen.json: not a summary name
  [1]
  $ rm -rf out && mkdir -p out/rk86/summary out/rk86/private && echo '{}' > out/rk86/private/p.json
  $ ln -s ../private/p.json out/rk86/summary/boot.json && $check out
  summary-check: boot.json: not a plain file
  [1]
