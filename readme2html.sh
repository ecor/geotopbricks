#!/bin/sh
## Regenerate README.html from README.md (GitHub-flavoured Markdown) with pandoc.
## Usage, from the package root:  sh readme2html.sh
## The same command is run by the GitHub Action .github/workflows/readme-html.yaml
## at every push that changes README.md.
set -e
pandoc README.md -f gfm -t html5 -s \
  --metadata pagetitle="geotopbricks" -V maxwidth=60em \
  -o README.html
echo "README.html updated"
