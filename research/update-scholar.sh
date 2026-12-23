#!/usr/bin/env bash
# Refreshes research/scholar.json from Google Scholar (through SerpApi).
# If that fails, it uses the numbers already on the live site, and if that
# fails too, the copy saved in the repo. It never stops the build.
set -uo pipefail
cd "$(dirname "$0")"

tmp=$(mktemp)
valid() { jq -e '(.citations | length > 0) and (.publications | length > 0)' "$tmp" > /dev/null 2>&1; }

curl -fsS --max-time 60 --retry 2 -G https://serpapi.com/search.json \
  --data-urlencode "engine=google_scholar_author" \
  --data-urlencode "author_id=JWNJV9UAAAAJ" \
  --data-urlencode "num=100" \
  --data-urlencode "api_key=${SERPAPI_KEY:-}" |
  jq --arg today "$(date -u +%F)" '{
    updated: $today,
    citations: [.cited_by.graph[] | {year: (.year | tonumber), n: .citations}],
    publications: ([.articles[].year | select(. != null and . != "") | tonumber]
      | group_by(.) | map({year: .[0], n: length}))
  }' > "$tmp"

if valid; then
  mv "$tmp" scholar.json
  echo "Scholar numbers refreshed."
elif curl -fsS --max-time 30 https://follhim.net/research/scholar.json > "$tmp" && valid; then
  mv "$tmp" scholar.json
  echo "::warning::Google Scholar fetch failed. Kept the numbers on the live site."
else
  echo "::warning::Google Scholar fetch failed. Using the numbers saved in the repo."
fi
