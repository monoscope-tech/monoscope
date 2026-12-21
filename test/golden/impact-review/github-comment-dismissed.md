### <picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/dismissed-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/dismissed.svg" alt="Dismissed" width="20" height="20" align="top"></picture> Mismatch · The second retry sent a new key, so the provider saw two charges.

**Dismissed** by ada · this proof no longer counts for the pull request.

**🟡 Merge risk: medium**

<details><summary>Review summary</summary>

Adds retries to payment capture. A second timeout can charge a customer twice, and the give-up path is silent in production.

</details>

Production impact unknown · The query returned data outside the review window.

#### Worth checking in production

- **Gives up after three timeouts** · It retried a fourth time before giving up.
- Count captures with two or more retries in the last week, then add a test for a double timeout. · [`capture.ts:88`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR88)
- Log the provider error and mark the span as an error before returning. · [`capture.ts:120`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR120)

<details><summary>Finding details</summary>

[`capture.ts:88`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR88) · A retried capture reuses the same idempotency key only on the first retry; a second timeout sends a fresh key, so a slow provider can charge twice.

[`capture.ts:120`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR120) · The give-up branch swallows the provider error, so a failed capture leaves no log or span error.

</details>

<table>
<tr><th width="50%">Merge-base · exit 1</th><th width="50%">This PR <code>aaaaaaaa</code></th></tr>
<tr><td><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-base-1.png?sig=s" alt="Capture retried twice" width="100%"></td><td><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head-1.png?sig=s" alt="Capture retried twice" width="100%"></td></tr>
</table>

<details><summary>Watch clip</summary>

<a href="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.mp4?sig=s"><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.gif?sig=s" alt="Recording" width="100%"></a>

[Watch full video](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.mp4?sig=s)

</details>

**Also checked** · 1 match · 1 differs · 1 blocked · 1 skipped · 1 unverified

<picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/differs-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/differs.svg" alt="Differs" width="16" height="16" align="absmiddle"></picture> Gives up after three timeouts · *Differs*<br>
<picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/matches-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/matches.svg" alt="Matches" width="16" height="16" align="absmiddle"></picture> Retries a timed-out capture once<br>
<picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/blocked-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/blocked.svg" alt="Blocked" width="16" height="16" align="absmiddle"></picture> Charges a live card · *Blocked*<br>
<picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/skipped-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/skipped.svg" alt="Skipped" width="16" height="16" align="absmiddle"></picture> Retries on a 500 from the provider · *Skipped*<br>
<picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/unverified-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/unverified.svg" alt="Unverified" width="16" height="16" align="absmiddle"></picture> Shows the retry count in the receipt · *Unverified*

<details><summary><picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/matches-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/matches.svg" alt="Matches" width="16" height="16" align="absmiddle"></picture> Retries a timed-out capture once</summary>

The capture command now retries after the first timeout and succeeds.

<sub>Before · Merge-base · Recording</sub>

<a href="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base.mp4?sig=s"><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base.gif?sig=s" alt="Recording" width="100%"></a>

[Watch full video](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base.mp4?sig=s) · [0:00 Open the receipt](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base.mp4?sig=s#t=0) · [0:06 Retry the charge](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base.mp4?sig=s#t=6.4) · [0:14 Read the retry count](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base.mp4?sig=s#t=14.2)

<sub>After · This PR <code>aaaaaaaa</code> · Recording</sub>

<a href="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s"><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.gif?sig=s" alt="Recording" width="100%"></a>

[Watch full video](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s) · [0:00 Open the receipt](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s#t=0) · [0:06 Retry the charge](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s#t=6.4) · [0:14 Read the retry count](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s#t=14.2)

<table>
<tr><th width="50%">Merge-base</th><th width="50%">This PR <code>aaaaaaaa</code></th></tr>
<tr><td><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base-1.png?sig=s" alt="Receipt card" width="100%"></td><td><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head-1.png?sig=s" alt="Receipt card" width="100%"></td></tr>
</table>

<sub>This PR <code>aaaaaaaa</code></sub>

<img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head-2.png?sig=s" alt="Retry history" width="1280">

</details>

<details><summary>3 claims not checked</summary>

- **Charges a live card** · The VM has no Stripe live key, so no real charge could be made.

- **Retries on a 500 from the provider** · The fixture provider never returns a 500; left to the integration suite.

- **Shows the retry count in the receipt** · The receipt page needs a browser, which this review cannot record.

</details>

[Check setup](https://app.monoscope.tech/p/00000000-0000-0000-0000-000000000000/settings/code-mappings)

<details><summary>Merge-risk details</summary>

| Check | Verdict | Risk |
| :-- | :-- | :-- |
| **Impact** | ⚠️ large | Changes how payment captures are retried<br>checkout-api serves every order |
| **Verification** | 👀 decent | No test covers a capture that times out twice |
| **Error detection** | ⚠️ poor | The new retry path logs nothing when it gives up |

</details>

<details><summary>Coverage gaps (2)</summary>

- No load test covers the retry backoff.
- Provider-side duplicates are not visible in this project's telemetry.

</details>

<!-- Proof results for coding agents (monoscope:proof-data)
tested commit aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
c1 matches: Retries a timed-out capture once
  observed: The capture command now retries after the first timeout and succeeds.
  image "Receipt card" (merge base): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base-1.png?sig=s
  image "Receipt card" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head-1.png?sig=s
  image "Retry history" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head-2.png?sig=s
  recording "full video" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s
c2 differs: Reuses the idempotency key on every retry
  observed: The second retry sent a new key, so the provider saw two charges.
  image "Capture retried twice" (merge base): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-base-1.png?sig=s
  image "Capture retried twice" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head-1.png?sig=s
  recording "full video" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.mp4?sig=s
c3 unverified: Shows the retry count in the receipt
  observed: The receipt page needs a browser, which this review cannot record.
c4 differs: Gives up after three timeouts
  observed: It retried a fourth time before giving up.
c5 blocked: Charges a live card
  observed: The VM has no Stripe live key, so no real charge could be made.
c6 skipped: Retries on a 500 from the provider
  observed: The fixture provider never returns a 500; left to the integration suite.
not verified: No load test covers the retry backoff.
not verified: Provider-side duplicates are not visible in this project's telemetry.
mocked: Stripe (sandbox key; captures replayed from a fixture)
not run: receipt mailer (needs a Postmark token)
dismissed by ada
merge risk: medium
-->

<sub>[`aaaaaaa`](https://github.com/acme/checkout/commit/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa) · Jan 1 to Jan 8, 2025 · mocked: Stripe (sandbox key; captures replayed from a fixture) · not run: receipt mailer (needs a Postmark token) · [Full review](https://app.monoscope.tech/p/x/ai/runs/y) · [Review settings](https://app.monoscope.tech/p/00000000-0000-0000-0000-000000000000/settings/code-mappings) · Comment `@monoscope restore` to undo the dismissal</sub>