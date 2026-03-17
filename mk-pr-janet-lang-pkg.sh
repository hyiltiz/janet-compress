#!/usr/bin/env bash
# Create a PR to add compress to the janet-lang/pkgs package index.
#
# Prerequisites:
#   - gh CLI authenticated on github.com
#   - hyiltiz/janet-compress pushed to GitHub (git push -u origin main)

set -euo pipefail

PKG_NAME="compress"
PKG_URL="https://github.com/hyiltiz/janet-compress.git"
UPSTREAM="janet-lang/pkgs"
FORK_BRANCH="add-${PKG_NAME}"

# Verify janet-compress is publicly reachable
echo "Checking that ${PKG_URL} is accessible..."
if ! git ls-remote "${PKG_URL}" HEAD >/dev/null 2>&1; then
  echo "ERROR: ${PKG_URL} is not reachable."
  echo "Push first:  cd $(pwd) && git push -u origin main"
  exit 1
fi

# Fork the upstream repo (idempotent — gh handles existing forks)
echo "Forking ${UPSTREAM}..."
gh repo fork "${UPSTREAM}" --clone=false

FORK_REPO="hyiltiz/pkgs"
WORKDIR=$(mktemp -d)
trap 'rm -rf "${WORKDIR}"' EXIT

echo "Cloning fork into temp directory..."
gh repo clone "${FORK_REPO}" "${WORKDIR}" -- --depth=1

cd "${WORKDIR}"
git remote add upstream "https://github.com/${UPSTREAM}.git"
git fetch upstream master
git checkout -b "${FORK_BRANCH}" upstream/master

# Insert the new entry in sorted position
# The file is alphabetically sorted. 'compress' goes after 'cmd'.
python3 -c "
import re, sys

with open('pkgs.janet', 'r') as f:
    content = f.read()

# Verify not already present
if '${PKG_NAME}' in content:
    print('ERROR: ${PKG_NAME} already exists in pkgs.janet')
    sys.exit(1)

# Insert after 'cmd' entry (sorted order: cmd < compress < csv)
old = \"'cmd \\\"https://github.com/ianthehenry/cmd.git\\\"\"
new_entry = old + \"\n   '${PKG_NAME} \\\"${PKG_URL}\\\"\"
content = content.replace(old, new_entry)

with open('pkgs.janet', 'w') as f:
    f.write(content)
"

echo "Entry added. Diff:"
git diff pkgs.janet

git add pkgs.janet
git -c user.email="hyiltiz@gmail.com" -c user.name="Hörmet Yiltiz" \
  commit -m "Add ${PKG_NAME}: pure-Janet compression library"

echo "Pushing branch to fork..."
git push -u origin "${FORK_BRANCH}"

echo "Creating PR..."
gh pr create \
  --repo "${UPSTREAM}" \
  --head "hyiltiz:${FORK_BRANCH}" \
  --title "Add ${PKG_NAME}: pure-Janet compression library" \
  --body "$(cat <<'EOF'
Adds [janet-compress](https://github.com/hyiltiz/janet-compress), a pure-Janet
compression library implementing gzip, bzip2, xz, zstd, ZIP, PNG, and tar
from scratch. No C code, no FFI, no external dependencies.

Every algorithm (Huffman, LZ77, BWT, range coding, FSE/tANS, CRC32, XXH64)
is implemented in readable Janet. System interop is bidirectional for
gzip/bzip2/ZIP. Includes 13 test suites.
EOF
)"

echo "Done."
