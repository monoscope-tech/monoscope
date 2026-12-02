# Proposal: re-key API-key encryption from AES-256-CTR(null IV) to AES-256-GCM

Status: **draft — needs decision.** From the 2026-12 security review.

## Problem
`encryptAPIKey` (`src/Models/Projects/ProjectApiKeys.hs`) uses AES-256-CTR with a **null IV** and
one global secret, so every key shares a keystream; the DB also stores the full bearer token. A
known key + its id can, in principle, yield the keystream for other ids.

## Proposed change
- Version the stored format: `v2:` = AES-256-GCM with a per-key random 96-bit IV (IV + tag stored
  alongside ciphertext); legacy (unprefixed) values keep decrypting via the existing CTR path.
- `encryptAPIKey` always writes `v2:`; `decrypt` dispatches on the prefix. No forced rotation —
  keys re-encrypt opportunistically (on next mint) or via a one-off backfill job.
- Separate the three current uses of `API_KEY_ENCRYPTION_SECRET_KEY` (key encryption, widget/PNG
  HMAC, client-metadata AES) into distinct derived subkeys (HKDF) so one rotation doesn't break all.

## Decisions needed
- **Format change approval:** OK to introduce `v2:` and keep CTR decrypt for legacy rows?
- **Backfill:** opportunistic only, or a migration job that re-encrypts all rows?
- **Subkey split:** do it now (changes widget/PNG signatures → old signed URLs invalidate) or later?

## Risk / rollout
Decrypt stays backward-compatible, so no lockout. The subkey split is the risky part (it would
invalidate existing signed widget/PNG URLs), so it is called out separately and defaulted **off**.
