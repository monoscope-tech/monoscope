import { test, expect } from '@playwright/test';
import { DEMO_PROJECT, makeDashboard, deleteDashboard, mirrorToTf, sql } from './helpers';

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
  ['/rum', '/dashboards'],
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
  let posted = '';
  await page.route('**/ai/dock', async (route) => {
    if (route.request().method() !== 'POST') return route.continue();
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

// Regression: every view is a projection of one cached snapshot, but each tab still answered with a
// skeleton and a second request, and the two asked for differently spelled windows, so neither reused it.
test("switching views shows the loaded inventory without a skeleton between them", async ({ page }) => {
  test.skip(!process.env.E2E_BASE_URL, "Requires a disposable fixture database");
  // An empty inventory is never cached, so this needs a container reporting right now.
  const name = `e2e-warm-tabs-${Date.now()}`;
  const row = `project_id='${DEMO_PROJECT}' AND series_id='${name}'`;
  sql(`INSERT INTO otel_metrics (project_id,id,series_id,timestamp,metric_name,metric_type,value,resource___k8s___container___name,resource)
    VALUES ('${DEMO_PROJECT}',gen_random_uuid(),'${name}',now(),'container.cpu.usage','GAUGE',1,'${name}','${JSON.stringify({ k8s: { container: { name }, node: { name } }, container: { image: { name } } })}');`);
  mirrorToTf("otel_metrics", row);
  sql(`DELETE FROM otel_metrics WHERE ${row}`);
  await page.goto(`/p/${DEMO_PROJECT}/infrastructure/hosts`);
  await expect(page.locator("#hostsContainer:not([data-deferred-shell])")).toBeVisible();
  const requests: string[] = [];
  page.on("request", (r) => new URL(r.url()).pathname.endsWith("/infrastructure/images") && requests.push(r.url()));
  await page.locator('#main-navbar a[href*="/infrastructure/images"]').click();
  await expect(page.locator("#imagesContainer")).toBeVisible();
  await page.waitForTimeout(500);
  expect(requests.filter((url) => url.includes("deferred=1"))).toEqual([]);
  await expect(page.locator("[data-deferred-shell]")).toHaveCount(0);
});

// Regression: each server kept its own copy of the loaded data, so two switches in three still showed a skeleton.
test("an LLM tab stays on screen until the next one is ready", async ({ page }) => {
  await page.goto(`/p/${DEMO_PROJECT}/llm`);
  await expect(page.locator("#llmContainer:not([data-deferred-shell])")).toBeVisible();
  await page.evaluate(() => {
    (window as any).__shells = 0;
    new MutationObserver(() => { (window as any).__shells += document.querySelectorAll("#llmContainer[data-deferred-shell]").length; }).observe(document.body, { subtree: true, childList: true, attributes: true });
  });
  for (const view of ["topics", "signals", "scores", "conversations"]) {
    await page.locator(`#main-navbar a[href*="/llm?view=${view}"]`).click();
    await expect(page.locator(`#main-navbar a[href*="/llm?view=${view}"]`)).toHaveAttribute("aria-current", "page");
    await expect(page.locator("#llmContainer:not([data-deferred-shell])")).toBeVisible();
    expect(new URL(page.url()).searchParams.has("deferred")).toBe(false);
  }
  expect(await page.evaluate(() => (window as any).__shells)).toBe(0);
});

// Regression: a morph drops what a script added on load, and that script does not run again.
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
