### <picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/matches-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/matches.svg" alt="Matches" width="20" height="20" align="top"></picture> Shows the retry count in the receipt

**🟡 Merge risk: medium**

The receipt shows Retried once under the charge; before, it showed only the amount.

> [!CAUTION]
> **New issue: Receipt total overflows its card at 1280px**
> The total runs 9px past the receipt card on the right; it fits at 1440px. · [Watch recording](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s)

<details><summary>Review summary</summary>

Adds retries to payment capture. A second timeout can charge a customer twice, and the give-up path is silent in production.

</details>

Production impact unknown · The query returned data outside the review window.

#### Worth checking in production

- Count captures with two or more retries in the last week, then add a test for a double timeout. · [`capture.ts:88`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR88)
- Log the provider error and mark the span as an error before returning. · [`capture.ts:120`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR120)

<details><summary>Finding details</summary>

[`capture.ts:88`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR88) · A retried capture reuses the same idempotency key only on the first retry; a second timeout sends a fresh key, so a slow provider can charge twice.

[`capture.ts:120`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR120) · The give-up branch swallows the provider error, so a failed capture leaves no log or span error.

</details>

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

**Also checked** · 1 match

<picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/matches-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/matches.svg" alt="Matches" width="16" height="16" align="absmiddle"></picture> Retries a timed-out capture once

<details><summary><picture><source media="(prefers-color-scheme: dark)" srcset="https://app.monoscope.tech/public/assets/proof/matches-dark.svg"><img src="https://app.monoscope.tech/public/assets/proof/matches.svg" alt="Matches" width="16" height="16" align="absmiddle"></picture> Retries a timed-out capture once</summary>

The capture command retries after the first timeout and succeeds.

<table>
<tr><th width="50%">Merge-base · exit 1</th><th width="50%">This PR <code>aaaaaaaa</code></th></tr>
<tr><td><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-base-1.png?sig=s" alt="Capture retried twice" width="100%"></td><td><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head-1.png?sig=s" alt="Capture retried twice" width="100%"></td></tr>
</table>

<details><summary>Watch clip</summary>

<a href="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.mp4?sig=s"><img src="https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.gif?sig=s" alt="Recording" width="100%"></a>

[Watch full video](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.mp4?sig=s)

</details>

</details>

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
c1 matches: Shows the retry count in the receipt
  observed: The receipt shows Retried once under the charge; before, it showed only the amount.
  image "Receipt card" (merge base): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-base-1.png?sig=s
  image "Receipt card" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head-1.png?sig=s
  image "Retry history" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head-2.png?sig=s
  recording "full video" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s
c2 matches: Retries a timed-out capture once
  observed: The capture command retries after the first timeout and succeeds.
  image "Capture retried twice" (merge base): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-base-1.png?sig=s
  image "Capture retried twice" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head-1.png?sig=s
  recording "full video" (this PR): https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.mp4?sig=s
issue: Receipt total overflows its card at 1280px
  observed: The total runs 9px past the receipt card on the right; it fits at 1440px.
not verified: No load test covers the retry backoff.
not verified: Provider-side duplicates are not visible in this project's telemetry.
mocked: Stripe (sandbox key; captures replayed from a fixture)
not run: receipt mailer (needs a Postmark token)
merge risk: medium
-->

<sub>[`aaaaaaa`](https://github.com/acme/checkout/commit/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa) · Jan 1 to Jan 8, 2025 · mocked: Stripe (sandbox key; captures replayed from a fixture) · not run: receipt mailer (needs a Postmark token) · [Full review](https://app.monoscope.tech/p/x/ai/runs/y) · [Review settings](https://app.monoscope.tech/p/00000000-0000-0000-0000-000000000000/settings/code-mappings) · Accurate? [Yes](https://app.monoscope.tech/rate/up) · [No](https://app.monoscope.tech/rate/down) · `@monoscope prove it`</sub>