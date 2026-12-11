#!/usr/bin/env bash
# Generates a self-signed key/certificate pair for signing this plugin before
# publishing it to JetBrains Marketplace, per:
# https://plugins.jetbrains.com/docs/intellij/plugin-signing.html
#
# You'll be prompted twice for the SAME passphrase: once to encrypt the
# generated private key, once to decrypt it again. Pick a real passphrase -
# it becomes the value you put in PRIVATE_KEY_PASSWORD below. Nothing is
# passed on the command line, so it never ends up in your shell history or
# in `ps` output.
#
# Output (in --out-dir, default: intellij-plugin/certificate/):
#   private_encrypted.pem  - the encrypted private key (keep, or discard once private.pem works)
#   private.pem            - the decrypted private key (secret: never commit)
#   chain.crt              - the self-signed certificate chain (not secret, but keep with the key)
#
# After this, set as local env vars (for `./gradlew signPlugin`/`publishPlugin`)
# and as GitHub Actions repo secrets for CI:
#   CERTIFICATE_CHAIN      = contents of chain.crt
#   PRIVATE_KEY            = contents of private.pem
#   PRIVATE_KEY_PASSWORD   = the passphrase you entered below

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
OUT_DIR="$SCRIPT_DIR/../certificate"
DAYS=3650 # long-lived: rotating this means re-uploading a new chain and everyone re-trusting it
SUBJECT="/CN=bleep"
FORCE=false

while [[ $# -gt 0 ]]; do
  case "$1" in
    --out-dir) OUT_DIR="$2"; shift 2 ;;
    --days) DAYS="$2"; shift 2 ;;
    --subject) SUBJECT="$2"; shift 2 ;;
    --force) FORCE=true; shift ;;
    -h|--help)
      echo "Usage: $0 [--out-dir DIR] [--days N] [--subject /CN=...] [--force]"
      exit 0
      ;;
    *)
      echo "Unknown argument: $1" >&2
      exit 1
      ;;
  esac
done

if ! command -v openssl >/dev/null 2>&1; then
  echo "openssl not found on PATH." >&2
  exit 1
fi

mkdir -p "$OUT_DIR"

encrypted_key="$OUT_DIR/private_encrypted.pem"
private_key="$OUT_DIR/private.pem"
chain="$OUT_DIR/chain.crt"

for f in "$encrypted_key" "$private_key" "$chain"; do
  if [[ -e "$f" && "$FORCE" != true ]]; then
    echo "$f already exists. Pass --force to overwrite everything in $OUT_DIR." >&2
    exit 1
  fi
done

echo "1/3  Generating a 4096-bit RSA key, encrypted with a passphrase you'll choose now..."
openssl genpkey \
  -aes-256-cbc \
  -algorithm RSA \
  -out "$encrypted_key" \
  -pkeyopt rsa_keygen_bits:4096

echo
echo "2/3  Decrypting it with the same passphrase (enter it again)..."
openssl rsa \
  -in "$encrypted_key" \
  -out "$private_key"

echo
echo "3/3  Generating a self-signed certificate valid for $DAYS days..."
openssl req \
  -key "$private_key" \
  -new \
  -x509 \
  -days "$DAYS" \
  -subj "$SUBJECT" \
  -out "$chain"

chmod 600 "$encrypted_key" "$private_key"

echo
echo "Done. Wrote to $OUT_DIR:"
echo "  private_encrypted.pem"
echo "  private.pem"
echo "  chain.crt"
echo
echo "Set these for local signing and as GitHub Actions repo secrets for CI:"
echo "  CERTIFICATE_CHAIN     <- contents of $chain"
echo "  PRIVATE_KEY           <- contents of $private_key"
echo "  PRIVATE_KEY_PASSWORD  <- the passphrase you just entered"
echo
echo "private_encrypted.pem and private.pem are never to be committed - check that"
echo "$OUT_DIR is covered by .gitignore before doing anything else with these files."
