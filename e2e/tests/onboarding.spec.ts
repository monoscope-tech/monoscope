import { test, expect } from "@playwright/test";
import { DEMO_PROJECT, asDemoAdmin, assertStripeCheckout } from "./helpers";

const ONBOARDING_URL = `/p/${DEMO_PROJECT}/onboarding`;

test.describe("Onboarding flow", () => {
  test("free plan button submits once and follows the project redirect", async ({ page }) => {
    let submissions = 0;
    await page.route(`**/p/${DEMO_PROJECT}/onboarding/pricing`, async route => {
      submissions++;
      await route.fulfill({ status: 200, headers: { "HX-Redirect": `/p/${DEMO_PROJECT}/` }, body: "" });
    });
    await page.goto(`${ONBOARDING_URL}?step=Pricing`);
    await page.locator("#freePricing").getByRole("button", { name: "Start free", exact: true }).click();
    await expect(page).toHaveURL(new RegExp(`/p/${DEMO_PROJECT}/$`));
    await expect(page.locator("#home-ask-form")).toBeVisible();
    expect(submissions).toBe(1);
  });

  test("loads integration docs with HTML negotiation and switches framework guides", async ({ page }) => {
    const initialDocs = page.waitForResponse(response => new URL(response.url()).pathname === "/proxy/docs/sdks/nodejs/expressjs");
    // Not "load": the page embeds YouTube walkthroughs, and a stalled third-party iframe held it past the timeout.
    await page.goto(`${ONBOARDING_URL}?step=Integration`, { waitUntil: "domcontentloaded" });
    // Guides load when their panel scrolls into view, not with the page.
    await page.locator("#check-js").check();
    expect((await initialDocs).status()).toBe(200);
    const article = page.locator("#fw-content-js #mainArticle");
    await expect(article.getByRole("heading", { level: 1 })).toContainText(/Express/i);
    const notice = page.locator("#toastsParent > div").filter({ hasText: "No events found yet" });
    while (await notice.count()) await notice.first().getByRole("button", { name: "Dismiss notification", exact: true }).click();

    const nextDocs = page.waitForResponse(response => new URL(response.url()).pathname === "/proxy/docs/sdks/nodejs/fastifyjs");
    await page.locator('label[for="fw-tab-js-2"]').click();
    expect((await nextDocs).status()).toBe(200);
    await expect(article.getByRole("heading", { level: 1 })).toContainText(/Fastify/i);
  });

  test("3-step onboarding flows from project settings through instrumentation and alerts to Home without picking a plan", async ({ page, baseURL }) => {
    await asDemoAdmin(page, baseURL!);
    await page.goto(ONBOARDING_URL);
    await expect(page.getByText("Step 1 of 3")).toBeVisible();
    await expect(page.getByText("Set up your project")).toBeVisible();
    await page.locator("#projectName").fill("TestCorp");
    await page.locator('input[name="location"][value="eu"]').check({ force: true });
    await page.getByRole("button", { name: /Proceed/i }).click();

    await expect(page.getByText("Step 2 of 3")).toBeVisible();
    await expect(page.getByText("Connect your application")).toBeVisible();
    await expect(page.locator("#panel-github")).toBeVisible();
    await expect(page.getByRole("heading", { name: "What happens next" })).toBeVisible();
    const setupUrl = page.url();
    const otherHost = page.getByText("GitLab, Bitbucket or another host");
    await otherHost.click();
    await expect(page.locator("#repository-token-content")).toBeVisible();
    await expect(page).toHaveURL(setupUrl);
    await expect(page.getByText("Step 2 of 3")).toBeVisible();
    await otherHost.click();
    await expect(page.locator("#mcp-server-url")).toBeVisible();
    await expect(page.locator("#mcp-server-url")).toContainText("/mcp");
    await expect(page.getByRole("link", { name: "Open all integrations" })).toHaveAttribute("href", /settings\/integrations/);
    await expect(page.locator("#api-key-display")).toBeHidden();
    await page.getByText("API key and test event").click();
    await expect(page.locator("#api-key-display")).toBeVisible();
    await page.getByText("Use a coding agent", { exact: true }).click();
    await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
    await expect(page.locator("#prompt-src-backend")).toBeHidden();
    await page.getByRole("button", { name: "Copy setup prompt" }).click();
    await expect.poll(() => page.evaluate(async () => {
      const prompt = await navigator.clipboard.readText();
      return prompt.includes("MONOSCOPE_API_KEY") && prompt === document.getElementById("prompt-src-backend")?.textContent;
    })).toBe(true);
    await page.locator('.ai-target-pill[data-target="kubernetes"]').click();
    await expect(page.locator("#ai-target-kubernetes")).toBeVisible();
    await expect(page.locator("#quick-cmd-kubernetes")).toContainText("helm upgrade --install monoscope-otel");

    await page.getByText("How setup works").click();
    await expect(page.locator("#panel-github")).toBeVisible();

    await page.getByRole("link", { name: "Continue to alerts" }).click();
    await expect(page.getByText("Step 3 of 3")).toBeVisible();
    await expect(page.getByText("How should we notify you about issues?")).toBeVisible();

    await page.getByRole("button", { name: /Proceed/i }).click();
    await expect(page).toHaveURL(new RegExp(`/p/${DEMO_PROJECT}/?$`));
    await expect(page.locator("#home-ask-form")).toBeVisible();
  });

  test("the first SDK guide loads on selection and cannot replace a later framework", async ({ page, baseURL }) => {
    await asDemoAdmin(page, baseURL!);
    await page.goto(`${ONBOARDING_URL}?step=AutoInstrument`, { waitUntil: "domcontentloaded" });
    await page.getByText("Set up manually with an SDK").click();
    await page.getByText("Javascript", { exact: true }).click();
    const title = page.locator("#m-fw-content-js #mainArticle h1");
    await expect(title).toContainText(/Express/i);
    await page.locator("#m-guide-js").getByText("Fastify", { exact: true }).click();
    await expect(title).toContainText(/Fastify/i);
  });

  test("mobile setup exposes repository access and can reopen the same guide", async ({ page, baseURL }) => {
    await asDemoAdmin(page, baseURL!);
    await page.setViewportSize({ width: 390, height: 844 });
    await page.goto(`${ONBOARDING_URL}?step=AutoInstrument`, { waitUntil: "domcontentloaded" });
    await expect(page.getByRole("link", { name: "Connect GitHub", exact: true })).toBeInViewport();
    await expect(page.getByRole("link", { name: "Continue to alerts" })).toBeInViewport();
    const guide = page.locator("#guide-content");
    const agent = page.getByText("Use a coding agent", { exact: true });
    await agent.click();
    await expect(guide).toBeVisible();
    await guide.getByText("Preview prompt", { exact: true }).filter({ visible: true }).click();
    await guide.evaluate(el => { el.scrollTop = el.scrollHeight; });
    await expect.poll(() => guide.evaluate(el => el.scrollTop)).toBeGreaterThan(0);
    await page.getByRole("button", { name: "Back to selection" }).click();
    await agent.click();
    await expect(guide).toHaveJSProperty("scrollTop", 0);
    await page.getByRole("button", { name: "Back to selection" }).click();
    await expect(page.locator("#m-lang-js")).toBeHidden();
    await page.getByText("Set up manually with an SDK").click();
    for (let i = 0; i < 2; i++) {
      await page.getByText("Javascript", { exact: true }).click();
      await expect(page.locator("#docs-panel")).toBeVisible();
      await page.getByRole("button", { name: "Back to selection" }).click();
      await expect(page.locator("#docs-panel")).toBeHidden();
    }
  });

  test("moves from legacy profile setup to an instrumentable project", async ({ page, baseURL }) => {
    await asDemoAdmin(page, baseURL!);
    await page.goto(`${ONBOARDING_URL}?step=Info`);
    await expect(page.getByText("Step 1 of 5")).toBeVisible();
    await page.locator('input[name="firstName"]').fill("E2E");
    await page.locator('input[name="lastName"]').fill("Test");
    await page.locator('input[name="companyName"]').fill("TestCorp");
    await page.locator('select[name="companySize"]').selectOption("5 - 10");
    await page.locator('select[name="whereDidYouHearAboutUs"]').selectOption("twitter");
    await page.getByRole("button", { name: "Proceed" }).click();

    await expect(page.getByText("Step 2 of 5")).toBeVisible();
    await page.locator('input[name="location"][value="eu"]').check();
    await page.locator('input[name="functionality"][value="logs"]').check();
    await page.locator('input[name="functionality"][value="analytics"]').check();
    await page.getByRole("button", { name: "Proceed" }).click();

    await expect(page.getByText("Step 3 of 5")).toBeVisible();
    await expect(page.getByText("Slack")).toBeVisible();
    await expect(page.getByText("Discord")).toBeVisible();
    await page.getByRole("button", { name: "Proceed" }).click();
    await expect(page.getByText("Test notification sent")).toBeVisible();
    await page.getByRole("dialog", { name: "Test notification sent" }).getByRole("button", { name: "Proceed" }).click();

    await expect(page.getByText("Step 4 of 5")).toBeVisible();
    await expect(page.getByText("Your API Key", { exact: true })).toBeVisible();
    await expect(page.getByText("Applications")).toBeVisible();
    await expect(page.getByText("Infrastructure")).toBeVisible();
  });

  test("shows every plan and starts paid checkout", async ({ page }) => {
    await page.goto(`${ONBOARDING_URL}?step=Pricing`);
    await expect(page.getByRole("heading", { name: "Choose a plan" })).toBeVisible();
    await expect(page.locator("#freePricing")).toBeVisible();
    await expect(page.locator("#GraduatedPricing")).toBeVisible();
    await expect(page.locator("#SystemsPricing")).toBeVisible();
    await assertStripeCheckout(page, "#GraduatedPricing button");
  });
});
