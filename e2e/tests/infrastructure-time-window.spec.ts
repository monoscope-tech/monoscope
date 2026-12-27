import { randomUUID } from "node:crypto";
import { test, expect } from "@playwright/test";
import { DEMO_PROJECT, mirrorToTf, sql } from "./helpers";

const namespace = "e2e-infra-preset";
const cluster = "8b1deb4d-3b7d-4bad-9bdd-2b0d7b3dcb6d";
const provider = "e2e-infra-provider";
const cleanup = `DELETE FROM otel_metrics WHERE project_id='${DEMO_PROJECT}' AND resource->'k8s'->'namespace'->>'name'='${namespace}';`;
test.beforeAll(async ({ request }) => {
  test.setTimeout(90_000);
  if (!process.env.E2E_BASE_URL) return;
  sql(cleanup + [30, 600].map(age => `INSERT INTO otel_metrics (project_id,id,series_id,timestamp,metric_name,metric_type,value,resource___k8s___container___name,resource___k8s___pod___name,resource___k8s___namespace___name,resource)
    VALUES ('${DEMO_PROJECT}',gen_random_uuid(),'infra-preset-${age}','${new Date(Date.now() - age * 1000).toISOString()}','container.cpu.usage','GAUGE',1,'infra-preset-${age}','infra-preset-pod-${age}','${namespace}',
      '${JSON.stringify({ k8s: { container: { name: `infra-preset-${age}` }, pod: { name: `infra-preset-pod-${age}` }, namespace: { name: namespace }, cluster: { uid: cluster }, node: { name: `infra-preset-host-${age}` } }, container: { image: { name: `registry.example/infra-preset-${age}` } }, cloud: { provider, region: "e2e-infra-region" } })}');`).join(""));
  mirrorToTf("otel_metrics", `project_id='${DEMO_PROJECT}' AND resource->'k8s'->'namespace'->>'name'='${namespace}'`);
  // The snapshot cache is project-wide and keyed by the raw preset, so a parallel spec can hold a
  // pre-seed "5M" for its 30s TTL (#1124): wait out every key the preset tests click.
  for (const [since, host] of [["5m", "infra-preset-host-30"], ["5M", "infra-preset-host-30"], ["1H", "infra-preset-host-600"]]) await expect.poll(async () => {
    const response = await request.get(`/p/${DEMO_PROJECT}/infrastructure/hosts?${new URLSearchParams({ provider, group: "region", from: "", to: "", since, deferred: "1" })}`);
    expect(response.status()).toBe(200);
    return (await response.text()).includes(host);
  }, { timeout: 40_000 }).toBe(true);
});
test.afterAll(() => { if (process.env.E2E_BASE_URL) sql(cleanup); });

const views = [
  ["hosts", "hostsContainer", { provider, group: "region" }, "Search hosts"],
  ["images", "imagesContainer", { registry: "registry.example", runtime: "kubernetes" }, "Search images"],
  ["kubernetes", "kubernetesContainer", { resource: "pods", namespace, cluster }, "Search pods"],
  ["containers", "containersContainer", { namespace, cluster }, "Search containers"],
  ["host-map", "hostMapContainer", { provider, group: "region", fill: "memory" }, ""],
] as const;

for (const width of [390, 1440]) {
  test(`shared host controls preserve filters, columns and grouped exports at ${width}px`, async ({ page }) => {
    test.skip(!process.env.E2E_BASE_URL, "Requires a disposable fixture database");
    await page.setViewportSize({ width, height: 900 });
    await page.goto(`/p/${DEMO_PROJECT}/infrastructure/hosts?${new URLSearchParams({ provider, since: "1H" })}`);
    const container = page.locator('#hostsContainer');
    await expect(container.locator('tr[role="button"]')).toHaveCount(2);
    if (width === 1440) {
      await container.evaluate(async (target, url) => { await (window as any).htmx.ajax('GET', url, { target, swap: 'beforeend', select: '#imagesContainer-facets' }); }, `/p/${DEMO_PROJECT}/infrastructure/images?since=1H&deferred=1`);
      const other = page.locator('#imagesContainer-facets');
      await expect(other.getByRole('radio', { name: 'kubernetes', exact: true })).toBeVisible();
      const search = container.locator('#hostsContainer-facets').getByRole('searchbox');
      await search.fill(provider);
      await expect(other.getByRole('radio', { name: 'kubernetes', exact: true })).toBeVisible();
      await search.fill('');
      await other.evaluate(rail => rail.remove());
    }
    await expect(container.getByRole('button', { name: 'Customize', exact: true })).toBeInViewport();
    await expect(container.getByRole('button', { name: 'Export', exact: true })).toBeInViewport();
    await container.getByRole('button', { name: 'Customize', exact: true }).click();
    await container.locator('[data-column-toggle="CPU"]').uncheck();
    await container.getByRole('button', { name: 'Customize', exact: true }).click();
    await container.getByRole('combobox', { name: 'Group by', exact: true }).selectOption('region');
    await expect(page).toHaveURL(/group=region/);
    expect(new URL(page.url()).searchParams.get('provider')).toBe(provider);
    expect(new URL(page.url()).searchParams.get('since')).toBe('1H');
    expect(new URL(page.url()).searchParams.has('deferred')).toBe(false);
    await expect(container.locator('[data-table-group]')).toHaveCount(1);
    await expect(container.locator('td[data-column-key="CPU"]').first()).toBeHidden();
    const search = container.getByRole('searchbox', { name: 'Search hosts', exact: true });
    await search.fill('no-such-host');
    await expect(container.locator('[data-table-group]')).toBeHidden();
    await search.fill('');
    await expect(container.locator('[data-table-group]')).toBeVisible();
    const download = page.waitForEvent('download');
    await container.getByRole('button', { name: 'Export', exact: true }).click();
    const stream = await (await download).createReadStream();
    const chunks: Buffer[] = [];
    for await (const chunk of stream!) chunks.push(Buffer.from(chunk));
    const csv = Buffer.concat(chunks).toString();
    expect(csv.split('\n')).toHaveLength(3);
    expect(csv).not.toContain('"CPU"');
    expect(csv).toContain('infra-preset-host-30');
    expect(csv).toContain('infra-preset-host-600');
    await page.reload();
    await expect(container.locator('tr[role="button"]')).toHaveCount(2);
    await expect(container.locator('td[data-column-key="CPU"]').first()).toBeHidden();
    await container.getByRole('button', { name: 'Customize', exact: true }).click();
    await container.getByRole('button', { name: 'Reset columns', exact: true }).click();
    await expect(container.locator('td[data-column-key="CPU"]').first()).toBeVisible();
    if (width === 390) {
      const system = container.locator('[data-column-toggle="System"]');
      await expect(system).not.toBeChecked();
      await system.check();
      await expect(container.locator('td[data-column-key="System"]').first()).toBeVisible();
      await container.getByRole('button', { name: 'Reset columns', exact: true }).click();
      await expect(container.locator('td[data-column-key="System"]').first()).toBeHidden();
      await page.setViewportSize({ width: 1440, height: 900 });
      await expect(container.locator('td[data-column-key="System"]').first()).toBeVisible();
      await expect(system).toBeChecked();
    }
  });
}

test('shared Kubernetes tabs preserve scoped filters and column choices', async ({ page }) => {
  test.skip(!process.env.E2E_BASE_URL, "Requires a disposable fixture database");
  await page.goto(`/p/${DEMO_PROJECT}/infrastructure/kubernetes?${new URLSearchParams({ resource: 'pods', namespace, cluster, since: '1H' })}`);
  const container = page.locator('#kubernetesContainer');
  await expect(container.locator('tr[role="button"]')).toHaveCount(2);
  await container.getByRole('button', { name: 'Customize', exact: true }).click();
  await container.locator('[data-column-toggle="Memory"]').uncheck();
  await container.getByRole('button', { name: 'Customize', exact: true }).click();
  await container.getByRole('tab', { name: 'Nodes', exact: true }).click();
  await expect(page).toHaveURL(/resource=nodes/);
  const params = new URL(page.url()).searchParams;
  expect(params.get('namespace')).toBe(namespace);
  expect(params.get('cluster')).toBe(cluster);
  expect(params.get('since')).toBe('1H');
  await expect(container.locator('tr[role="button"]')).toHaveCount(2);
  await expect(container.locator('td[data-column-key="Memory"]').first()).toBeHidden();
});

for (const [route, container, filters, searchName] of views) {
  test(`${route} time presets refresh scoped inventory`, async ({ page }) => {
    test.skip(!process.env.E2E_BASE_URL, "Requires a disposable fixture database");
    await page.setViewportSize({ width: 390, height: 900 });
    const url = `/p/${DEMO_PROJECT}/infrastructure/${route}?${new URLSearchParams({ ...filters, from: "", to: "", since: "5m" })}`;
    await page.goto(url, { waitUntil: "domcontentloaded" });
    await expect(page.locator("[data-deferred-shell]")).toHaveCount(0, { timeout: 5_000 });
    const entries = page.locator(`#${container} ${route === "host-map" ? 'button[data-hx-get*="/infrastructure/hosts/detail"]' : 'tr[role="button"]'}`);
    await expect(entries).toHaveCount(1);
    if (route === "containers") await expect(page.getByText(/containers reporting in the final 5m of this range/)).toBeVisible();
    await page.locator('[popovertarget="n-timepicker-popover"]').click();
    await page.locator("[data-mobile-live-toggle]").click();
    await expect(page.locator("[data-time-transport]")).toHaveAttribute("data-interval", "0");
    await page.clock.install();
    const refresh = page.waitForRequest(request => { const url = new URL(request.url()); return url.pathname.endsWith(`/infrastructure/${route}`) && url.searchParams.get("deferred") === "1" && url.searchParams.get("since") === "1H"; });
    await page.locator('#n-timepicker-popover button[data-value="1H"]').click();
    await expect(page).toHaveURL(/since=1H/);
    await expect(entries).toHaveCount(2);
    if (route === "containers") await expect(page.getByText(/containers reporting in the final 15m of this range/)).toBeVisible();
    const params = new URL((await refresh).url()).searchParams;
    expect(params.getAll("since")).toEqual(["1H"]);
    expect(params.getAll("from")).toEqual([""]);
    expect(params.getAll("to")).toEqual([""]);
    for (const [key, value] of Object.entries(filters)) expect(params.getAll(key)).toEqual([value]);
    expect(await entries.evaluateAll(rows => rows.every(row => new URL(row.getAttribute("data-hx-get")!, location.origin).searchParams.get("since") === "1H"))).toBe(true);
    const focusTarget = searchName ? page.getByRole("searchbox", { name: searchName, exact: true }) : page.locator(`#${container} select[name="fill"]`);
    if (searchName) await focusTarget.fill("600");
    for (const [preset, count] of [["5M", 1], ["1H", 2]] as const) {
      await page.locator('[popovertarget="n-timepicker-popover"]').click();
      await page.locator(`#n-timepicker-popover button[data-value="${preset}"]`).click();
      await expect(entries).toHaveCount(count, { timeout: 20_000 });
      if (searchName) {
        await expect(focusTarget).toHaveValue("600");
        await expect(page.locator(`#${container} tr[role="button"]:visible`)).toHaveCount(preset === "1H" ? 1 : 0);
      }
      expect(new URL((await entries.first().getAttribute("data-hx-get"))!, page.url()).searchParams.get("since")).toBe(preset);
    }
    if (route === "hosts" || route === "host-map") await expect(page.locator(`#${container} select[name="group"]`)).toHaveValue("region");
    if (route === "host-map") await expect(focusTarget).toHaveValue("memory");
    await page.locator('[popovertarget="n-timepicker-popover"]').click();
    await page.locator("[data-mobile-live-toggle]").click();
    await expect(page.locator("[data-time-transport]")).toHaveAttribute("data-interval", "15000");
    await page.locator('[popovertarget="n-timepicker-popover"]').click();
    await focusTarget.focus();
    const tick = page.waitForResponse(response => {
      const url = new URL(response.url());
      return url.pathname.endsWith(`/infrastructure/${route}`) && url.searchParams.get("deferred") === "1" && url.searchParams.get("since") === "1H";
    });
    await page.clock.fastForward(15_000);
    await tick;
    await expect(focusTarget).toBeFocused();
    await expect(focusTarget).toHaveValue(searchName ? "600" : "memory");
    if (searchName) await expect(page.locator(`#${container} tr[role="button"]:visible`)).toHaveCount(1);
    await page.locator('[popovertarget="n-timepicker-popover"]').click();
    await page.getByRole("button", { name: "Previous time window", exact: true }).click();
    await expect.poll(() => new URL(page.url()).searchParams.get("from")).toBeTruthy();
    await expect(entries).toHaveCount(0);
    await page.locator('#n-timepicker-popover button[data-value="1H"]').click();
    await expect(entries).toHaveCount(2);
    const restored = new URL((await entries.first().getAttribute("data-hx-get"))!, page.url()).searchParams;
    expect(restored.get("since")).toBe("1H");
    expect(restored.get("from") || restored.get("to")).toBeFalsy();
    if (route === "containers") {
      await page.reload({ waitUntil: "domcontentloaded" });
      await expect(entries).toHaveCount(2);
      await entries.filter({ hasText: "600" }).press("Enter");
      const drawer = page.locator("#global-data-drawer-content");
      await expect(drawer.getByText(/^Pod:\s*infra-preset-pod-600$/)).toBeVisible();
      expect(new URL((await drawer.getByRole("link", { name: "View logs", exact: true }).getAttribute("href"))!, page.url()).searchParams.get("since")).toBe("1H");
    }
  });
  test(`${route} time presets replace held initial inventory`, async ({ page }) => {
    test.skip(!process.env.E2E_BASE_URL, "Requires a disposable fixture database");
    await page.setViewportSize({ width: 390, height: 900 });
    let release = () => {};
    const held = new Promise<void>(resolve => { release = resolve; });
    await page.route(`**/infrastructure/${route}?**`, async route => {
      const params = new URL(route.request().url()).searchParams;
      if (params.get("deferred") === "1" && params.get("since") === "5M") await held;
      await route.continue();
    });
    try {
      const initial = page.waitForRequest(request => new URL(request.url()).searchParams.get("deferred") === "1");
      await page.goto(`/p/${DEMO_PROJECT}/infrastructure/${route}?${new URLSearchParams({ ...filters, since: "5M" })}`, { waitUntil: "domcontentloaded" });
      await initial;
      await page.locator('[popovertarget="n-timepicker-popover"]').click();
      await page.locator("[data-mobile-live-toggle]").click();
      await expect(page.locator("[data-time-transport]")).toHaveAttribute("data-interval", "0");
      await page.locator('#n-timepicker-popover button[data-value="1H"]').click();
      release();
      await expect(page.locator("[data-deferred-shell]")).toHaveCount(0, { timeout: 5_000 });
      const entries = page.locator(`#${container} ${route === "host-map" ? 'button[data-hx-get*="/infrastructure/hosts/detail"]' : 'tr[role="button"]'}`);
      await expect(entries).toHaveCount(2);
      expect(new URL((await entries.first().getAttribute("data-hx-get"))!, page.url()).searchParams.get("since")).toBe("1H");
    } finally { release(); }
  });
}

for (const [route, container, filters] of views) {
  test(`${route} initial inventory does not wait for application script arrival`, async ({ page }) => {
    test.skip(!process.env.E2E_BASE_URL, "Requires a disposable fixture database");
    let release = () => {};
    const held = new Promise<void>(resolve => { release = resolve; });
    await page.route(/\/public\/assets\/(?:js\/main\.|web-components\/dist\/js\/index\.).*\.js$/, async route => { await held; await route.continue(); });
    try {
      // The server reads the first `since` and the shell's request the last. Nothing loads "3M", so no
      // cached snapshot lets the server answer without the shell under test.
      await page.goto(`/p/${DEMO_PROJECT}/infrastructure/${route}?${new URLSearchParams({ ...filters, from: "", to: "", since: "3M" })}&since=5m`, { waitUntil: "commit" });
      const entries = page.locator(`#${container} ${route === "host-map" ? 'button[data-hx-get*="/infrastructure/hosts/detail"]' : 'tr[role="button"]'}`);
      await page.waitForFunction(() => Boolean((window as any).htmx));
      await expect.poll(() => page.evaluate(() => typeof (window as any).params)).toBe("undefined");
      // The shell may have loaded automatically before this test reaches it.
      await page.evaluate(() => { const shell = document.querySelector("[data-deferred-shell]"); if (shell) (window as any).htmx.process(shell); });
      await expect(entries).toHaveCount(1);
      expect(new URL((await entries.first().getAttribute("data-hx-get"))!, page.url()).searchParams.get("since")).toBe("5m");
    } finally { release(); }
  });
}

test("the service map redraws for a new time range, keeping the typed filter and the range on its Env links", async ({ page, baseURL }) => {
  test.skip(!process.env.E2E_BASE_URL, "Requires a disposable fixture database");
  const uid = randomUUID(), sid = randomUUID(), pid = randomUUID();
  const edge = (age: string, target: string) => `('${pid}', now() - interval '${age}', 'prod', '', 'entry', '${target}', 'service', 10, 0, 10000000, '{"80":10}')`;
  sql(`INSERT INTO users.users (id, email) VALUES ('${uid}', '${uid}@example.com');
       INSERT INTO users.persistent_sessions (id, user_id) VALUES ('${sid}', '${uid}');
       INSERT INTO projects.projects (id, title) VALUES ('${pid}', 'Service map range');
       INSERT INTO projects.project_members (project_id, user_id, permission) VALUES ('${pid}', '${uid}', 'admin');
       INSERT INTO apis.service_dependency_edges_env
         (project_id, bucket, env, source_key, source_kind, target_key, target_kind, req_count, error_count, sum_duration_ns, lat_hist)
       VALUES ${edge("5 minutes", "checkout-now")}, ${edge("5 hours", "checkout-earlier")};`);
  try {
    await page.context().addCookies([{ name: "monoscope_session", value: sid, url: baseURL! }]);
    await page.goto(`/p/${pid}/service_map?since=1H`);
    const node = (name: string) => page.locator(`[data-map-nodes] [data-key="${name}"]`);
    await expect(node("checkout-now")).toBeVisible();
    await expect(node("checkout-earlier")).toHaveCount(0);
    await page.getByRole("searchbox", { name: "Filter services" }).fill("earlier");
    await expect(node("checkout-now")).toHaveCSS("opacity", "0.25");
    const requests: string[] = [];
    page.on("request", request => { if (request.url().includes("/service_map?")) requests.push(request.url()); });
    // Resting on the map must not fetch it: a long range is a heavy page to load for nothing.
    await node("checkout-now").hover();
    await page.locator('[popovertarget="n-timepicker-popover"]').click();
    await page.locator('#n-timepicker-popover button[data-value="24H"]').click();
    await expect(node("checkout-earlier")).toBeVisible();
    await node("checkout-earlier").hover();
    await page.waitForTimeout(500);
    expect(requests).toHaveLength(1);
    await expect(page.locator("#service-map-counts")).toHaveText("3 services · 2 dependencies");
    await expect(page.getByRole("searchbox", { name: "Filter services" })).toHaveValue("earlier");
    await expect(node("checkout-now")).toHaveCSS("opacity", "0.25");
    await expect(node("checkout-earlier")).toHaveCSS("opacity", "1");
    await expect(page.getByRole("link", { name: "prod", exact: true })).toHaveAttribute("href", /since=24H/);
  } finally {
    sql(`DELETE FROM apis.service_dependency_edges_env WHERE project_id = '${pid}'; DELETE FROM projects.projects WHERE id = '${pid}'; DELETE FROM users.users WHERE id = '${uid}';`);
  }
});
