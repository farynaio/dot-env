#!/usr/bin/env python3
import sys
import os
import pymupdf

# Removes external links and JS from PDF.

if len(sys.argv) < 2:
    print(f"Usage: {sys.argv[0]} <input.pdf> [output.pdf]", file=sys.stderr)
    sys.exit(1)

input_path = sys.argv[1]
base, _ = os.path.splitext(input_path)
output_path = sys.argv[2] if len(sys.argv) > 2 else f"{base}_clean.pdf"

if not os.path.isfile(input_path):
    print(f"Error: '{input_path}' does not exist or is not a file.", file=sys.stderr)
    sys.exit(1)

doc = pymupdf.open(input_path)

for page in doc:
    for link in page.get_links():
        if link["kind"] != pymupdf.LINK_GOTO:
            page.delete_link(link)

root = doc.pdf_catalog()
for key in ("/JavaScript", "/JS", "/OpenAction", "/AA"):
    doc.xref_set_key(root, key, "null")

doc.save(output_path, garbage=4, deflate=True)
print(f"Done: {output_path}")