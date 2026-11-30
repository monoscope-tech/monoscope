### Fixes [Retain retry tokens](<https://monoscope.example/p/00000000-0000-0000-0000-000000000000/issues/00000000-0000-0000-0000-000000000002>)
**Critical** · `test-service` · 12 affected requests · first seen Nov 24, 2026

**Likely cause:** Runtime drops retry token ‹code› --› & test

**Fix:** Preserve retry tokens

| | Base BASE123 | This PR HEAD456 |
| :-- | :-- | :-- |
| Regression test | ❌ Fails | ✅ Passes |

[Watch the walkthrough and open the verification evidence](<https://monoscope.example/p/00000000-0000-0000-0000-000000000000/issue-fixes/00000000-0000-0000-0000-000000000001>)


**Before** · the regression fails on the base branch<br>![Before](https://github.com/user-attachments/assets/00000000-0000-4000-8000-000000000001)

**After** · the same regression passes on this branch<br>![After](https://github.com/user-attachments/assets/00000000-0000-4000-8000-000000000002)
