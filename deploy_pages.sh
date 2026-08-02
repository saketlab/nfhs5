#!/usr/bin/env bash
# deploy_pages.sh - rebuild the pkgdown site and push to gh-pages
#
# Usage: bash deploy_pages.sh
#
# Prerequisites:
#   - MOSPI_KEY set in ~/.Renviron (needed to run API vignettes)
#   - R packages: pkgdown, nesstarR, mospiR
#   - SSH access to github.com/saketkc/mospiR

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "$0")" && pwd)"
WORKTREE="/tmp/mospir-gh-pages"
REMOTE="origin"
BRANCH="gh-pages"

echo "==> Rebuilding pkgdown site..."
#Rscript -e "pkgdown::build_site(lazy = FALSE)"

echo "==> Removing developer-only pages from docs/..."
rm -f "$REPO_ROOT/docs/CLAUDE.html"
rm -f "$REPO_ROOT/docs/plan.html"
rm -f "$REPO_ROOT/docs/gaps.html"
rm -f "$REPO_ROOT/docs/NESSTAR_FORMAT.html"
rm -f "$REPO_ROOT/docs/test.html"

echo "==> Setting up worktree for $BRANCH..."
# Remove stale worktree if one exists
if [ -d "$WORKTREE" ]; then
  git -C "$REPO_ROOT" worktree remove --force "$WORKTREE" 2>/dev/null || true
  rm -rf "$WORKTREE"
fi

# Create a clean temp directory (not a worktree yet)
mkdir -p "$WORKTREE"

# Clone only the gh-pages branch if it exists, otherwise start fresh
if git -C "$REPO_ROOT" ls-remote --exit-code "$REMOTE" "refs/heads/$BRANCH" > /dev/null 2>&1; then
  echo "==> $BRANCH branch exists - checking it out into worktree..."
  git -C "$REPO_ROOT" worktree add "$WORKTREE" "$BRANCH"
  rm -rf "${WORKTREE:?}"/*
else
  echo "==> $BRANCH branch does not exist - creating orphan..."
  rm -rf "$WORKTREE"
  git -C "$REPO_ROOT" worktree add --detach "$WORKTREE"
  git -C "$WORKTREE" checkout --orphan "$BRANCH"
  git -C "$WORKTREE" rm -rf . 2>/dev/null || true
fi

echo "==> Copying docs/ into worktree..."
cp -r "$REPO_ROOT/docs/." "$WORKTREE/"

echo "==> Committing..."
git -C "$WORKTREE" add -A
git -C "$WORKTREE" commit -m "Deploy pkgdown site ($(date '+%Y-%m-%d %H:%M'))"

echo "==> Pushing to $REMOTE/$BRANCH..."
git -C "$WORKTREE" push "$REMOTE" "$BRANCH"

echo "==> Cleaning up worktree..."
git -C "$REPO_ROOT" worktree remove --force "$WORKTREE"

echo ""
echo "Done. Site will be live at https://saketkc.github.io/nesstarR"
echo "First time? Enable Pages at: https://github.com/saketkc/nesstarR/settings/pages"
echo "  Source: Deploy from a branch | Branch: gh-pages | Folder: / (root)"
