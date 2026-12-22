#!/bin/bash
# Decide whether this CI run tests anything.  It tests when Lisp source or
# the CI itself has changed since the last commit on this branch whose run
# passed with the tests of SBCL on Linux actually run, or, on a branch with no
# such commit yet, since the last one on main; when there is no such commit
# there either, or this script can't tell, it tests.  It prints its reasons to
# the job summary and writes test=true or test=false to GITHUB_OUTPUT.
#
# Both workflows use it, and both compare with the runs of ci.yml.  So a system
# of other-systems.yml that got no machine is not a reason to test again.
#
# Lisp source: *.lisp and *.asd.  The CI itself: .github/workflows/**,
# .github/ci/** and *.ps1 (the LispWorks runner, which CI checks with SBCL).
#
# This is bash, as the other scripts in .github/ci/ are, because it runs
# before any Lisp is installed.
#
# Environment: GH_TOKEN, REPO (owner/name), BRANCH (the run's branch or
# tag), HEAD_SHA (the commit under test), EVENT (the run's event).

set -u

# The job whose tests must have run and passed for a run to count.
TEST_JOB='sbcl'
TEST_STEP='Run the tests'
PATTERN='(\.lisp$|\.asd$|\.ps1$|^\.github/workflows/|^\.github/ci/)'

decide() {
  echo "test=$1" >> "$GITHUB_OUTPUT"
  echo "Tests: $1. $2" | tee -a "$GITHUB_STEP_SUMMARY"
  exit 0
}

# Anything that fails from here on means: test.
trap 'decide true "The check of what changed failed, so everything is tested."' ERR
set -o errexit -o pipefail -o errtrace

if [ "$EVENT" = workflow_dispatch ]; then
  decide true "Started by hand."
fi

# True when the run with id $1 ran the test step of that job and it passed.
tested_run() {
  local jobs
  jobs=$(gh api "repos/$REPO/actions/runs/$1/jobs?per_page=100")
  jq -e --arg name "$TEST_JOB" --arg step "$TEST_STEP" \
     '[.jobs[] | select(.name == $name) | .steps[] | select(.name == $step and .conclusion == "success")] | length > 0' \
     <<< "$jobs" > /dev/null
}

# Print the last commit on branch $1, before the one under test, whose run
# passed with its tests run, or nothing.
last_tested() {
  local runs id sha
  runs=$(gh api "repos/$REPO/actions/workflows/ci.yml/runs?branch=$1&status=success&per_page=50" \
           --jq '.workflow_runs[] | "\(.id) \(.head_sha)"')
  while read -r id sha; do
    [ -n "$id" ] || continue
    [ "$sha" != "$HEAD_SHA" ] || continue
    git merge-base --is-ancestor "$sha" "$HEAD_SHA" 2> /dev/null || continue
    if tested_run "$id"; then
      echo "$sha"
      return 0
    fi
  done <<< "$runs"
}

# A new branch has no run of its own, so it is compared with main.
base=$(last_tested "$BRANCH")
if [ -z "$base" ] && [ "$BRANCH" != main ]; then
  base=$(last_tested main)
fi

if [ -z "$base" ]; then
  decide true "No earlier commit on $BRANCH or main passed with its tests run, so everything is tested."
fi

changed=$(git diff --name-only "$base" "$HEAD_SHA")
if grep -qE "$PATTERN" <<< "$changed"; then
  decide true "Lisp source or CI changed since ${base:0:7}, the last commit tested and passed: $(grep -E "$PATTERN" <<< "$changed" | awk 'NR <= 5' | paste -sd ' ')"
fi
decide false "Nothing but $(grep -c . <<< "$changed" || true) other file(s) changed since ${base:0:7}, the last commit tested and passed, so the tests are skipped."
