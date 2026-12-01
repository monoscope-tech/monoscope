### Fixes [Retain retry tokens](<https://monoscope.example/p/00000000-0000-0000-0000-000000000000/issues/00000000-0000-0000-0000-000000000002>)
**Critical** · `test-service` · 12 affected requests · first seen Nov 24, 2026

**Likely cause:** Runtime drops retry token ‹code› --› & test

**Fix:** Preserve retry tokens

| | Base BASE123 | This PR HEAD456 |
| :-- | :-- | :-- |
| Regression test | ❌ Fails | ✅ Passes |

**Proof:** Monoscope's proof and impact review of this pull request posts below, recording the behaviour on the base branch and on this one. [Verification evidence and walkthrough](<https://monoscope.example/p/00000000-0000-0000-0000-000000000000/issue-fixes/00000000-0000-0000-0000-000000000001>)

