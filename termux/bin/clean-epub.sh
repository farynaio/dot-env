#!/bin/bash

# Removes external links from EPUB file.

if command -v zip >/dev/null 2>&1; then
  if [ $# -eq 0 ] ; then
    echo "Usage: my_clean_epub [input.epub]"
    return 1
  else
    CWD=$(pwd)
    TMPDIR=$(mktemp -d)
    unzip "${1}" -d "${TMPDIR}/"
    cd "${TMPDIR}"
    find . -name "*.xhtml" -exec sed -i 's|<a hrefs="https\?://[^"]*"[^>]*>[^<]*</a>||g' {} \;
    zip -r "${CWD}/${1%.epub}_clean.epub" .
    cd "$CWD"
    # echo "$TMPDIR"
    rm -r "$TMPDIR"
  fi
else
  echo "'zip', 'unzip', 'sed' need to be installed!"
  return 1
fi