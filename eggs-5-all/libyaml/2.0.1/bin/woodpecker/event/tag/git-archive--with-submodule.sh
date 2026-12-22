#!/usr/bin/env bash

set -exuo pipefail

CI_REPO_NAME="${CI_REPO_NAME}" && test -n "${CI_REPO_NAME}"
#CI_COMMIT_TAG="${CI_COMMIT_TAG}" && test -n "${CI_COMMIT_TAG}"

git submodule update --init --recursive
git submodule foreach sh -c 'git archive HEAD '"--prefix=$CI_REPO_NAME/"'$(realpath --relative-to=$(git rev-parse --show-superproject-working-tree) .)/ | tar x -C $(git rev-parse --show-superproject-working-tree)/.local'

#find .local/. -type l -delete
rm .local/$CI_REPO_NAME/git/github/pantoniou/libfyaml/doc/include
#XXX: `test-new-egg` cannot process link to directory

git archive HEAD --prefix="$CI_REPO_NAME/" | tar x -C .local
