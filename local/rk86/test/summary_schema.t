The one shape of a published summary.

  $ check=$PWD/../../scripts/summary-check.sh
  $ summary() { rm -rf out && mkdir -p out/rk86/summary && cat > out/rk86/summary/${1:-boot}.json && $check out; }

No summaries at all, and a good one, which is rewritten as parsed:

  $ $check empty
  summary-check: 0 summaries
  $ summary <<'END'
  > { "case": "boot", "match": false,
  >   "ranges": [ { "first": 0, "last": 30207 }, { "first": 30416, "last": 32755 } ],
  >   "counts": { "frames": 2, "fetches": 123456 } }
  > END
  summary-check: 1 summaries
  $ cat out/rk86/summary/boot.json
  {"case":"boot","counts":{"fetches":123456,"frames":2},"match":false,"ranges":[{"first":0,"last":30207},{"first":30416,"last":32755}]}
  $ echo '{"case":"free text","case":"boot","ranges":[],"match":true,"counts":{}}' | summary
  summary-check: 1 summaries
  $ cat out/rk86/summary/boot.json
  {"case":"boot","counts":{},"match":true,"ranges":[]}

An extra field is rejected, at the top or in a range:

  $ echo '{"case":"boot","ranges":[],"match":true,"counts":{},"screen":"x"}' | summary
  summary-check: boot.json: not a summary
  [1]
  $ echo '{"case":"boot","ranges":[{"first":0,"last":1,"data":"x"}],"match":true,"counts":{}}' | summary
  summary-check: boot.json: not a summary
  [1]

So are a missing field, free text, a count that is no natural number, a range that is none, and a second
document:

  $ bad() { echo "$1" | summary > log 2>&1 && echo "accepted: $1" || cat log; }
  $ bad '{"case":"boot","ranges":[],"match":true}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"Boot reached","ranges":[],"match":true,"counts":{}}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"boot","ranges":[],"match":"yes","counts":{}}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"boot","ranges":[],"match":true,"counts":{"n":"1"}}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"boot","ranges":[],"match":true,"counts":{"n":1.5}}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"boot","ranges":[],"match":true,"counts":{"a b":1}}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"boot","ranges":[{"first":2,"last":1}],"match":true,"counts":{}}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"boot","ranges":[{"first":0,"last":65536}],"match":true,"counts":{}}'
  summary-check: boot.json: not a summary
  $ bad '{"case":"boot","ranges":[],"match":true,"counts":{}} {}'
  summary-check: boot.json: not a summary
  $ bad ''
  summary-check: boot.json: not a summary

The file's name is published too, and a link is not followed:

  $ echo '{"case":"boot","ranges":[],"match":true,"counts":{}}' | summary 'A screen'
  summary-check: A screen.json: not a summary name
  [1]
  $ rm -rf out && mkdir -p out/rk86/summary out/rk86/private && echo '{}' > out/rk86/private/p.json
  $ ln -s ../private/p.json out/rk86/summary/boot.json && $check out
  summary-check: boot.json: not a plain file
  [1]
