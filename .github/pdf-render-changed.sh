#!/bin/sh
# Writes changed=true to $GITHUB_OUTPUT when pdf-summary, the pyexplore pin or the
# ODB's side of the payload contract (PdfSummaryJobPayload and its shared
# fixture) changed since $1.
set -eu

base=$1
changed=false
if [ -z "$base" ] || ! git cat-file -e "$base^{commit}" 2>/dev/null; then
  changed=true
elif git diff --name-only "$base" HEAD | grep -q \
       -e '^modules/pdf-summary/' \
       -e '^modules/service/src/main/scala/lucuma/odb/service/PdfSummaryJobPayload\.scala$' \
       -e '^modules/service/src/test/resources/lucuma/odb/summary/' \
  || git diff "$base" HEAD -- build.sbt | grep -q '^[-+]lazy val pyexploreRef'; then
  changed=true
fi
echo "changed=$changed" >> "${GITHUB_OUTPUT:-/dev/stdout}"
