import { test, expect } from '@playwright/test';
import { DEMO_PROJECT, makeDashboard, deleteDashboard } from './helpers';

const project = `/p/${DEMO_PROJECT}`;
const cases = [
  ['/live_tail', '/log_explorer'],
  ['/metrics', '/log_explorer'],
  ['/service_map', '/log_explorer'],
  ['/infrastructure/containers', '/infrastructure/hosts'],
  ['/infrastructure/images', '/infrastructure/hosts'],
  ['/infrastructure/kubernetes', '/infrastructure/hosts'],
  ['/infrastructure/host-map', '/infrastructure/hosts'],
  ['/endpoints', '/api_catalog'],
  ['/apis', '/settings'],
  ['/manage_members', '/settings'],
  ['/manage_billing', '/settings'],
  ['/dashboards', '/dashboards'],
  ['/issues', '/issues'],
  ['/rum', '/rum'],
  ['/product', '/product'],
  ['/monitors', '/monitors'],
];

// These pages must identify the active section without application JavaScript.
test.describe('server-rendered sidebar', () => {
  test.use({ javaScriptEnabled: false });
  for (const [path, section] of cases) {
    test(`${path} highlights its sidebar section`, async ({ page }) => {
      await page.goto(project + path, { waitUntil: 'domcontentloaded' });
      const active = page.locator('#main-sidenav .main-nav-link[aria-current="page"]');
      await expect(active).toHaveCount(1);
      await expect(active).toHaveAttribute('href', project + section);
      await expect(active).toHaveClass(/\bactive\b/);
    });
  }
});

test('Explorer stays highlighted through tab navigation and browser history', async ({ page }) => {
  await page.goto(project + '/metrics');
  const explorer = page.locator(`#main-sidenav .main-nav-link[href="${project}/log_explorer"]`);
  const explorerViews = page.getByRole('navigation', { name: 'Explorer views' });
  await expect(explorer).toHaveAttribute('aria-current', 'page');
  await explorerViews.getByRole('link', { name: 'Live Tail', exact: true }).click();
  await expect(page).toHaveURL(/\/live_tail(?:\?|$)/);
  await expect(explorer).toHaveAttribute('aria-current', 'page');
  await explorerViews.getByRole('link', { name: 'Service Map', exact: true }).click();
  await expect(page).toHaveURL(/\/service_map(?:\?|$)/);
  await expect(explorer).toHaveAttribute('aria-current', 'page');
  await page.goBack();
  await expect(page).toHaveURL(/\/live_tail(?:\?|$)/);
  await expect(explorer).toHaveAttribute('aria-current', 'page');
  await page.goForward();
  await expect(page).toHaveURL(/\/service_map(?:\?|$)/);
  await expect(explorer).toHaveAttribute('aria-current', 'page');
});

// A letter typed on the page opens the palette; any query leads with Ask AI, so Enter hands it to
// the floating assistant with the page it was asked from, while ↓ still reaches the log search.
test('command palette asks the assistant by default and keeps logs one step down', async ({ page }) => {
  // Chrome 161 returns a promise from scrollIntoView; arrow keys pressed before it settles must still count.
  await page.addInitScript(() => { Element.prototype.scrollIntoView = () => new Promise<void>(() => {}); });
  let posted = '';
  await page.route('**/ai/dock', async (route) => {
    // The dock's own first load comes last: asked before it, the palette used to leave the dock shut.
    if (route.request().method() !== 'POST') return void setTimeout(() => route.continue().catch(() => {}), 4000);
    posted = route.request().postData() ?? '';
    await route.fulfill({ contentType: 'text/html', body: '<div id="ai-dock"><input type="checkbox" id="ai-dock-open" hx-morph-skip></div>' });
  });
  await page.goto(project + '/dashboards');
  await page.locator('body').press('m');
  const input = page.locator('#cmd-palette-input');
  await expect(input).toHaveValue('m');
  await input.pressSequentially('ake a dashboard');
  const active = page.locator('#cmd-palette-results [role=option].active');
  await expect(active).toContainText('Ask AI');
  // The lazily loaded items re-run the filter when they land, which re-selects the first row.
  await expect(async () => {
    await input.press('ArrowDown');
    await expect(active).toContainText('Search logs for', { timeout: 500 });
  }).toPass();
  await input.press('ArrowUp');
  await input.press('Enter');
  await expect(page.locator('#ai-dock-open')).toBeChecked();
  const form = new URLSearchParams(posted);
  expect([form.get('query'), form.get('allowActions'), form.get('path')]).toEqual(['make a dashboard', 'true', new URL(page.url()).pathname + new URL(page.url()).search]);
});

test('command palette opens on Cmd+K, drills back on Escape, and closes on Escape or backdrop click', async ({ page }) => {
  await page.goto(project + '/dashboards');
  const dialog = page.locator('#cmd-palette-backdrop');
  const input = page.locator('#cmd-palette-input');
  await page.keyboard.press('ControlOrMeta+k');
  await expect(dialog).toBeVisible();
  await expect(input).toBeFocused();
  // Typing while already open goes into the input rather than re-triggering type-to-open.
  await input.pressSequentially('dash');
  await expect(input).toHaveValue('dash');
  await page.keyboard.press('Escape');
  await expect(dialog).toBeHidden();
  // Backdrop click closes the native <dialog>.
  await page.keyboard.press('ControlOrMeta+k');
  await expect(dialog).toBeVisible();
  await dialog.locator('form.modal-backdrop button').click({ force: true });
  await expect(dialog).toBeHidden();
});

// Regression: morphing a dashboard's deeper-nested navbar into Explorer's showed the closed time-range list inline.
test('morphing from a dashboard never lays out the closed time picker inline', async ({ page }) => {
  const dash = await makeDashboard(page, `E2E Navbar Morph ${Date.now()}`);
  try {
    await page.evaluate(() => {
      const w = window as any;
      w.leaked = '';
      new MutationObserver(() => {
        const el = document.getElementById('n-timepicker-popover');
        const display = el && !el.matches(':popover-open') && getComputedStyle(el).display;
        if (display && display !== 'none') w.leaked ||= display;
      }).observe(document.documentElement, { subtree: true, childList: true, attributes: true });
    });
    await page.locator(`#main-sidenav .nav-flyout a[href^="${project}/log_explorer"]`).first().evaluate((a: HTMLElement) => a.click());
    await expect(page.locator('#log-explorer-all-traces')).toBeVisible();
    expect(await page.evaluate(() => (window as any).leaked)).toBe('');
  } finally {
    await deleteDashboard(page, dash);
  }
});

test("a tagged dashboard opens from its product's menu", async ({ page }) => {
  const dash = await makeDashboard(page, `E2E Tagged ${Date.now()}`);
  try {
    await page.locator('[aria-label="Open context menu"]').first().click();
    await page.getByText('Edit details', { exact: true }).first().click();
    await page.getByRole('textbox', { name: 'Tags' }).fill('checkout, rum');
    await page.getByRole('textbox', { name: 'Tags' }).press('Enter');
    const rum = page.locator('#main-sidenav .main-nav-link[aria-label="Real User Monitoring"]');
    await expect(rum).toHaveAttribute('aria-current', 'page');
    await page.goto(`${project}/monitors`);
    await rum.hover();
    await page.locator('#main-sidenav .nav-flyout').getByRole('link', { name: dash.title }).filter({ visible: true }).click();
    await expect(page).toHaveURL(new RegExp(dash.id));
    await expect(rum).toHaveAttribute('aria-current', 'page');
  } finally {
    await deleteDashboard(page, dash);
  }
});

test('time picker releases its document click handler when HTMX removes it', async ({ page }) => {
  const errors: string[] = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(project + '/metrics');
  await expect.poll(() => page.evaluate(() => Boolean((window as any)['n-picker']))).toBe(true);
  await page.locator('#n-timepicker-root').evaluate(element => {
    element.dispatchEvent(new Event('htmx:beforeCleanupElement', { bubbles: true }));
    element.remove();
  });
  await page.locator('body').click();
  expect(errors).toEqual([]);
  expect(await page.evaluate(() => (window as any)['n-picker'])).toBeUndefined();
});

test('time picker load retry stops after its root is removed', async ({ page }) => {
  const errors: string[] = [];
  page.on('pageerror', error => errors.push(error.message));
  let release!: () => void;
  const blocked = new Promise<void>(resolve => { release = resolve; });
  await page.route('**/deps/easepick/**', async route => {
    await blocked;
    await route.continue();
  });
  await page.goto(project + '/metrics', { waitUntil: 'commit' });
  await page.locator('#n-timepicker-root').waitFor({ state: 'attached' });
  expect(await page.evaluate(() => typeof (window as any).easepick)).toBe('undefined');
  await page.locator('#n-timepicker-root').evaluate(element => element.remove());
  release();
  await expect.poll(() => page.evaluate(() => typeof (window as any).easepick)).toBe('object');
  await page.waitForTimeout(200);
  expect(errors).toEqual([]);
});

// Regression: pages put their libraries in <head>, which a sidebar link (a #main-content swap)
// never delivers, so API docs reached that way had no Swagger UI.
test('API docs reached from the sidebar renders Swagger UI', async ({ page }) => {
  const errors: string[] = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(project + '/');
  await page.locator(`#main-sidenav .nav-flyout a[href^="${project}/api_catalog/docs"]`).first().evaluate((a: HTMLElement) => a.click());
  await expect(page.locator('#swagger-ui .swagger-ui')).toBeAttached();
  expect(errors).toEqual([]);
});

// Regression: #ai-dock-open loads asynchronously via hx-trigger="load", shifting unnamed checkbox
// indices between initial parse and unload; without autocomplete="off", browser back restored
// #details-drawer-mode's checked state onto #details-open, opening an empty drawer over the page.
test('browser back from RUM dashboard to Home never opens an empty details drawer', async ({ page }) => {
  await page.goto(project + '/', { waitUntil: 'networkidle' });
  await expect(page.locator('#ai-dock-open')).toBeAttached();
  await page.locator(`a[href*="${project}/rum"]`).first().click();
  await expect(page).toHaveURL(/\/dashboards\//);
  await page.waitForLoadState('networkidle');
  await page.goBack();
  await page.waitForLoadState('networkidle');
  await expect(page.locator('#details-open')).not.toBeChecked();
  await expect(page.locator('#global-data-drawer')).not.toBeChecked();
});

// Regression: Explorer's docked details panel survived the morph, leaving a screen-high blank below every page opened from it.
test('pages opened from Explorer end where their content does, and Explorer keeps its docked panel', async ({ page }) => {
  const panel = page.locator('#log_details_container');
  const open = (path: string) => page.locator(`#main-sidenav a.main-nav-link[href^="${project}/${path}"]`).first().click();
  for (const mode of ['inline', 'drawer']) {
    await page.goto(project + '/log_explorer');
    await page.evaluate((m) => localStorage.setItem('log_details_mode', m), mode);
    for (const path of ['llm', 'issues']) {
      await open(path);
      await expect(page).toHaveURL(new RegExp(`/${path}`));
      await expect(panel).toHaveCSS('position', 'fixed');
      await open('log_explorer');
      await expect(page).toHaveURL(/\/log_explorer/);
      await expect(panel).toHaveCSS('position', mode === 'drawer' ? 'fixed' : 'relative');
    }
  }
});

// Regression: links with a flyout lost their htmx attributes, so ten sections reloaded the whole
// document, and the flyout then faded out from the viewport's top-left corner.
test('every sidebar section swaps in place, without a reload or a stray flyout', async ({ page }) => {
  await page.goto(project + '/');
  await page.evaluate(() => {
    const w = window as any;
    w.sameDocument = true;
    w.strayFlyout = '';
    w.swaps = 0;
    document.addEventListener('htmx:after:swap', (e: any) => { if (e.detail.ctx.request.headers['HX-Boosted']) w.swaps++; });
    const watch = () => {
      for (const el of document.querySelectorAll<HTMLElement>('.nav-flyout:not([data-placed])'))
        if (getComputedStyle(el).visibility === 'visible') w.strayFlyout ||= el.innerText.slice(0, 40);
      requestAnimationFrame(watch);
    };
    watch();
  });
  const sections = page.locator('#main-sidenav a.main-nav-link[href^="/p/"]');
  expect(await sections.count()).toBeGreaterThan(8);
  for (const name of await sections.evaluateAll((as) => as.map((a) => a.getAttribute('aria-label')!))) {
    const swaps = await page.evaluate(() => (window as any).swaps);
    await page.locator(`#main-sidenav a.main-nav-link[aria-label="${name}"]`).click();
    await expect.poll(() => page.evaluate(() => (window as any).swaps), { message: name }).toBe(swaps + 1);
    expect(new URL(page.url()).pathname, name).toContain(project);
  }
  expect(await page.evaluate(() => [(window as any).sameDocument, (window as any).strayFlyout])).toEqual([true, '']);
});

test('navigation opens a page at its top; Back returns to the previous one where it was left', async ({ page }) => {
  await page.goto(project + '/api_catalog');
  await expect(page.locator('#ai-dock-open')).toBeAttached();
  const scrollTop = () => page.evaluate(() => document.getElementById('main-content')!.scrollTop);
  await page.evaluate(() => {
    for (const id of ['main-sidenav', 'ai-dock']) (document.getElementById(id) as any).survives = true;
    // A filter synced into the URL replaces the entry's state, which htmx needs to restore it.
    history.replaceState({}, '', location.pathname + '?since=1H');
  });
  await page.addStyleTag({ content: '#main-content::after { content: ""; display: block; height: 3000px }' });
  await page.evaluate(() => { document.getElementById('main-content')!.scrollTop = 250; });
  await page.locator('#main-sidenav a.main-nav-link[aria-label="Dashboards"]').click();
  await expect(page.locator('#pageTitleText')).toHaveText('Dashboards');
  expect(await scrollTop()).toBe(0);
  await page.goBack();
  await expect(page.locator('#pageTitleText')).toHaveText('API Catalog');
  await expect(page).toHaveURL(/api_catalog\?since=1H$/);
  await expect.poll(scrollTop).toBe(250);
  await expect(page.locator('#main-sidenav a[aria-current="page"]')).toHaveAttribute('aria-label', 'API Catalog');
  expect(await page.evaluate(() => ['main-sidenav', 'ai-dock'].map((id) => (document.getElementById(id) as any).survives))).toEqual([true, true]);
});

// Links carry no htmx attributes of their own: the shell makes them swap, and page-navigation.ts
// sends anything that is not a page of this shell to a real navigation.
test('in-page links and pickers swap the page; errors and other shells load natively', async ({ page }) => {
  const dash = await makeDashboard(page, `E2E Nav Link ${Date.now()}`);
  const mark = () => page.evaluate(() => { (window as any).sameDocument = true; });
  const same = () => page.evaluate(() => Boolean((window as any).sameDocument));
  try {
    await page.goto(project + '/dashboards');
    await mark();
    await page.locator('#main-content').getByRole('link', { name: dash.title }).click();
    await expect(page).toHaveURL(new RegExp(dash.id));
    await expect(page.locator('#main-navbar')).toContainText(dash.title);
    expect(await same()).toBe(true);
    await page.evaluate(() => (window as any).setQueryParamAndReload('env', 'staging'));
    await expect(page).toHaveURL(/env=staging/);
    expect(await same()).toBe(true);
    for (const path of ['/no-such-page', '/onboarding']) {
      await page.goto(project + '/dashboards');
      await mark();
      await page.locator('#main-content').getByRole('link', { name: dash.title }).evaluate((a: HTMLAnchorElement, href) => { a.setAttribute('href', href); a.click(); }, project + path);
      await expect.poll(() => same().catch(() => true), { message: path }).toBe(false);
      await expect(page.locator('#main-sidenav')).toHaveCount(0);
    }
  } finally {
    await deleteDashboard(page, dash);
  }
});

// Their server markup is empty, so a morph onto the same page used to leave them connected and blank.
test('elements that render themselves survive a swap to the page they are on', async ({ page }) => {
  for (const [path, parts] of [['/live_tail', ['live-tail']], ['/log_explorer', ['query-editor', 'query-builder', 'analysis-builder']]] as const) {
    await page.goto(project + path);
    for (const part of parts) await expect(page.locator(`#main-content ${part} > *`).first()).toBeAttached();
    // Polled: Playwright can report a promise left pending across the URL change as a destroyed page. A reload loses the mark.
    await page.evaluate(() => {
      document.addEventListener('htmx:after:swap', (e: any) => { if (e.detail.ctx.request.action.includes('env=staging')) (window as any).swapped = true; });
      (window as any).setQueryParamAndReload('env', 'staging');
    });
    await expect.poll(() => page.evaluate(() => (window as any).swapped)).toBe(true);
    for (const part of parts) await expect(page.locator(`#main-content ${part} > *`).first(), `${part} on ${path}`).toBeAttached();
  }
});

// Regression: a tab answered with a skeleton and a second request. Caching the data hid that only when the
// same server answered again, so two switches in three still flashed.
for (const [section, tabs] of Object.entries({
  llm: ["/llm?view=datasets", "/llm?view=evals", "/llm?view=conversations"],
  "infrastructure/hosts": ["containers", "images", "kubernetes", "host-map", "hosts"].map((tab) => `/infrastructure/${tab}`),
})) {
  test(`a ${section} tab stays on screen until the next one is ready`, async ({ page }) => {
    await page.goto(`/p/${DEMO_PROJECT}/${section}`);
    await expect(page.locator("#main-content")).toBeVisible();
    await expect(page.locator("[data-deferred-shell]")).toHaveCount(0);
    await page.evaluate(() => {
      (window as any).__shells = 0;
      new MutationObserver(() => { (window as any).__shells += document.querySelectorAll("[data-deferred-shell]").length; }).observe(document.body, { subtree: true, childList: true, attributes: true });
    });
    for (const tab of tabs) {
      const link = page.locator(`#main-navbar a[href*="${tab}"]`);
      await link.click();
      await expect(link).toHaveAttribute("aria-current", "page");
      expect(page.url()).toContain(tab);
      expect(page.url()).not.toContain("deferred");
      await page.waitForTimeout(300);
    }
    expect(await page.evaluate(() => (window as any).__shells)).toBe(0);
  });
}

test("a swap onto the same page keeps the time zone list and hidden columns", async ({ page }) => {
  await page.goto(`${project}/settings`);
  const zones = page.locator('select[name="timeZone"] option');
  await expect.poll(() => zones.count()).toBeGreaterThan(100);
  await page.evaluate(() => { (window as any).__swapped = false; document.addEventListener("htmx:after:swap", () => { (window as any).__swapped = true; }); });
  await page.locator('#main-sidenav a.main-nav-link[aria-label="Settings"]').click();
  await page.waitForFunction(() => (window as any).__swapped);
  expect(await zones.count()).toBeGreaterThan(100);

  await page.goto(`${project}/infrastructure/hosts`);
  const toggle = page.locator('[data-column-toggle]').nth(2);
  await page.getByRole("button", { name: "Customize", exact: true }).click();
  await toggle.uncheck();
  await expect(toggle).toHaveAttribute("data-forced", "true");
  const refreshed = page.waitForResponse((r) => r.url().includes("deferred=1"));
  await page.evaluate(() => window.dispatchEvent(new CustomEvent("update-query", { detail: { source: "auto-refresh" } })));
  await refreshed;
  await page.waitForTimeout(500);
  await expect(toggle).toHaveAttribute("data-forced", "true");
  await page.locator('#main-navbar a[href*="/infrastructure/containers"]').click();
  await expect(page.locator("#containersContainer:not([data-deferred-shell])")).toBeVisible();
  await expect(page.locator("[data-column-toggle][data-forced]"), "a choice made on Hosts moved to a Containers column").toHaveCount(0);
});

test("an Explorer chart that failed to load says so, and the next chart tab loads it", async ({ page }) => {
  let refuse = true;
  await page.route(/\/widget\?/, route => refuse ? route.fulfill({ status: 403, body: "" }) : route.continue());
  await page.goto(`${project}/log_explorer?since=1H`);
  const chart = page.locator("#visualization-widget-container");
  await page.locator("label:has(#viz-timeseries)").click();
  await expect(chart).toContainText("Couldn't load this chart");
  refuse = false;
  await page.locator("label:has(#viz-timeseries_line)").click();
  await expect(chart.locator("#visualization-widget")).toBeVisible();
  await expect(chart).not.toContainText("Couldn't load this chart");
});

test("the page keeps its place when the editor takes over a query that wraps", async ({ page }) => {
  await page.setViewportSize({ width: 390, height: 844 });
  const height = () => page.locator("query-editor").first().evaluate(editor => editor.getBoundingClientRect().height);
  let load!: () => void;
  const held = new Promise<void>(resolve => { load = resolve; });
  await page.route(/\.js(\?|$)/, async route => { await held; await route.continue(); });
  await page.goto(`${project}/rum/sessions`, { waitUntil: "commit" });
  await expect(page.locator("query-editor textarea[data-query-input]").first()).toBeVisible();
  const before = await height();
  expect(before).toBeGreaterThan(60);
  load();
  await expect(page.locator("query-editor .cm-content").first()).toBeVisible();
  expect(Math.abs(await height() - before)).toBeLessThanOrEqual(4);
});

test("a dashboard picker without options fetches them when reached for, then opens", async ({ page }) => {
  const asked: string[] = [];
  await page.route(/\/chart_data\?.*query_sql=/, route => {
    const params = new URL(route.request().url()).searchParams;
    if (params.get("data_type") !== "text") return route.continue();
    asked.push(params.get("since") ?? "");
    return route.fulfill({ json: { data_text: [["/checkout"], ["/cart"]] } });
  });
  await page.goto(`${project}/product?since=30D`);
  await page.goto(page.url().replace("/tab/overview", "/tab/funnel"));
  const picker = page.locator("fieldset.dash-variable", { hasText: "Step 1" });
  await expect(picker.locator(".tagify")).toBeVisible();
  expect(asked).toEqual([]);
  await picker.locator(".tagify").click();
  await page.locator(".tagify__dropdown").getByText("/cart", { exact: true }).click();
  await expect(page).toHaveURL(/var-step1=%2Fcart/);
});

test("switching LLM views does not flash a help card nobody opened", async ({ page }) => {
  await page.goto(`${project}/llm?view=conversations`);
  await expect(page.locator("#llmForm_page")).toBeVisible();
  await page.evaluate(() => {
    const seen: string[] = ((window as any).ghosts = []);
    document.addEventListener("transitionrun", e => {
      const card = e.target as HTMLElement;
      if (card.matches("[popover]:not(:popover-open)") && card.offsetHeight > 0) seen.push(card.id);
    }, true);
  });
  await page.locator('#main-sidenav a[href*="view=evals"], #side-nav-menu a[href*="view=evals"]').first().evaluate((a: HTMLElement) => a.click());
  await expect(page.getByText("New eval").first()).toBeVisible();
  await page.waitForTimeout(300);
  expect(await page.evaluate(() => (window as any).ghosts)).toEqual([]);
});

test("opening a page from the command palette swaps it in and remembers it", async ({ page }) => {
  await page.goto(`${project}/issues`);
  await page.evaluate(() => { (window as any).sameDocument = true; });
  await page.keyboard.press("ControlOrMeta+k");
  await page.locator("#cmd-palette-input").pressSequentially("api cat");
  const recent = page.waitForRequest(/command-palette\/recents/);
  await page.locator(`#cmd-palette-results a[role=option][href="${project}/api_catalog"]:visible`).first().click();
  await expect(page).toHaveURL(/\/api_catalog/);
  expect(new URLSearchParams((await recent).postData() ?? "").get("url")).toBe(`${project}/api_catalog`);
  await expect(page.locator("#cmd-palette-backdrop")).toBeHidden();
  expect(await page.evaluate(() => (window as any).sameDocument)).toBe(true);
});

test("the login page keeps its place while the logo loads", async ({ browser }) => {
  const page = await browser.newPage({ viewport: { width: 390, height: 844 }, storageState: { cookies: [], origins: [] } });
  const logo = Promise.withResolvers<void>();
  await page.route("**/logo_black.svg*", async route => { await logo.promise; await route.continue(); });
  await page.goto("/login", { waitUntil: "domcontentloaded" });
  const heading = page.getByRole("heading").first();
  const before = await heading.boundingBox();
  logo.resolve();
  await page.waitForLoadState("load");
  expect((await heading.boundingBox())?.y).toBe(before?.y);
  await page.close();
});
