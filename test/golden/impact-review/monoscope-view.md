### ⚠️ Reuses the idempotency key on every retry

The second retry sent a new key, so the provider saw two charges.

*Merge-base · exit 1*

![Capture retried twice](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-base-1.png?sig=s)

*This PR `aaaaaaaa`*

![Capture retried twice](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head-1.png?sig=s)

[Watch recording](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-2-head.mp4?sig=s)

**Also checked** · 1 match · 1 differs · 1 blocked · 1 skipped · 1 not verified

- ⚠️ Gives up after three timeouts
- ✅ Retries a timed-out capture once · [Watch recording](https://app.monoscope.tech/p/x/reviews/r/proofs/proof-1-head.mp4?sig=s)
- ⛔ Charges a live card
- ⏭️ Retries on a 500 from the provider
- 👀 Shows the retry count in the receipt

> **Gives up after three timeouts** — It retried a fourth time before giving up.

> **Monoscope could not run 1 of 6 checks** in this repository's proof environment, so they say nothing about this pull request. That is Monoscope's to fix, not this pull request's, and it repairs the setup on its own; if the app needs test keys or a seed account, add them in its [proof environment](https://app.monoscope.tech/p/00000000-0000-0000-0000-000000000000/settings/code-mappings)

#### 🟡 Merge risk: medium

Adds retries to payment capture. A second timeout can charge a customer twice, and the give-up path is silent in production.

| Check | Verdict | Risk |
| :-- | :-- | :-- |
| **Impact** | ⚠️ large | Changes how payment captures are retried; checkout-api serves every order |
| **Verification** | 👀 decent | No test covers a capture that times out twice |
| **Error detection** | ⚠️ poor | The new retry path logs nothing when it gives up |

*✅ Passing: Alignment · Rollback cost*

#### Worth checking in production (2)

> **[`src/payments/capture.ts:88`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR88)**
> A retried capture reuses the same idempotency key only on the first retry; a second timeout sends a fresh key, so a slow provider can charge twice.
> **Next:** Count captures with two or more retries in the last week, then add a test for a double timeout.
> *[checkout-api (production)](https://app.monoscope.tech/p/x/log_explorer): 120.3K events, 312 errors · [checkout-api](https://app.monoscope.tech/p/x/settings): query results*

> **[`src/payments/capture.ts:120`](https://github.com/acme/checkout/pull/42/files#diff-5badcd3e5097afa5539d90a33dfe2c3d239f41513fa07ece41696a1a74ab438bR120)**
> The give-up branch swallows the provider error, so a failed capture leaves no log or span error.
> **Next:** Log the provider error and mark the span as an error before returning.
> *[checkout-api (production)](https://app.monoscope.tech/p/x/log_explorer): 120.3K events, 312 errors · [checkout-api](https://app.monoscope.tech/p/x/settings): query results*

**What this review could not verify**

- No load test covers the retry backoff.
- Provider-side duplicates are not visible in this project's telemetry.


Reviewed [`aaaaaaa`](https://github.com/acme/checkout/commit/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa) with production telemetry from Jan 1 to Jan 8, 2025 · mocked: Stripe (sandbox key; captures replayed from a fixture) · not run: receipt mailer (needs a Postmark token) · [Review settings](https://app.monoscope.tech/p/00000000-0000-0000-0000-000000000000/settings/code-mappings)