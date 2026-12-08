#!/bin/sh
# Build and (re)start the pipeline container from the commit that is checked out.
# On the server:
#   git fetch && git checkout <commit-or-tag> && ./deploy.sh
set -eu
cd "$(dirname "$0")"

if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
  echo "Uncommitted changes in $(pwd): commit or stash them before deploying." >&2
  exit 1
fi

if [ -z "${GITHUB_PAT:-}" ] && ! grep -q '^GITHUB_PAT=.' .env 2>/dev/null; then
  echo "GITHUB_PAT is not set (in the environment or in .env): the container needs it to publish." >&2
  exit 1
fi

PIPELINE_COMMIT=$(git rev-parse HEAD)
export PIPELINE_COMMIT

docker compose build
docker compose up -d

echo "Pipeline container now runs commit $PIPELINE_COMMIT"
echo "Dry run (no publish):  docker compose exec estimate Rscript run_pipeline.R"
