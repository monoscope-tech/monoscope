import { test, expect, Page } from "@playwright/test";
import { DEMO_PROJECT } from "./helpers";

// Pages that between them pull in every lazily-imported chunk (log-list,
// query-editor, session-replay, widgets).
const PAGES = ["log_explorer", "dashboards", "apis", "endpoints"].map(
  (p) => `/p/${DEMO_PROJECT}/${p}`,
);

const BUNDLE = /\/web-components\/dist\/(js|assets)\/.*\.js/;

// Data-layer failures (a dropped pool connection, a slow query) are the backend's
// problem and are surfaced to the user by the page itself. This spec is about
// client-side integrity, so they must not turn it red.
const TRANSIENT = /Query execution failed|Failed to load resource|net::ERR_/;

// Strip only query strings: two different modules can both be named "dist".
// The served build manifest, rather than an unhashed basename, identifies assets.
const bundlePath = (url: string) => new URL(url).pathname;

/** Load a page and collect its JS requests plus anything the console/runtime complained about. */
async function load(page: Page, url: string) {
  const requests: string[] = [];
  const errors: string[] = [];
  page.on("request", (r) => BUNDLE.test(r.url()) && requests.push(r.url()));
  // The stack, not just the message: a bare "SyntaxError: Expected ',' or '}'"
  // names neither the file nor the call that threw, so a red run here says only
  // that some JSON on the page is malformed and leaves you bisecting for it.
  page.on("pageerror", (e) => errors.push(e.stack ?? String(e)));
  page.on("console", (m) => m.type() === "error" && errors.push(m.text()));

  await page.goto(url, { waitUntil: "networkidle" });
  // Lazy chunks are imported on htmx:afterSettle, after the initial network settles.
  await page.waitForTimeout(2000);

  return { requests, errors: errors.filter((e) => !TRANSIENT.test(e)) };
}

for (const url of PAGES) {
  // A bundle fetched twice means it was evaluated twice — two module graphs for one
  // document. That silently duplicates every custom element registration, worker and
  // htmx listener in it. Regression guard for the ?v=-on-the-Vite-entry bug, where
  // chunks importing the entry back as a bare ./index.js produced a second graph.
  test(`each bundle loads exactly once on ${url}`, async ({ page }) => {
    const { requests } = await load(page, url);
    const manifestResponse = await page.request.get("/public/assets/web-components/dist/manifest.json");
    expect(manifestResponse.ok()).toBe(true);
    const manifest = await manifestResponse.json() as Record<string, { file: string; assets?: string[] }>;
    const currentAssets = new Set(Object.values(manifest).flatMap(entry =>
      [entry.file, ...(entry.assets ?? [])].map(file => `/public/assets/web-components/dist/${file}`),
    ));
    const byPath = new Map<string, string[]>();
    for (const u of requests)
      byPath.set(bundlePath(u), (byPath.get(bundlePath(u)) ?? []).concat(u));
    const twice = [...byPath.values()].filter((us) => us.length > 1);
    expect(twice, `loaded more than once:\n${twice.join("\n")}`).toEqual([]);
    // Vite lists module chunks in the manifest; worker entry files under assets/
    // are emitted separately. Duplicate requests are checked for both above.
    const stale = [...byPath.keys()].filter(path => path.includes("/dist/js/") && !currentAssets.has(path));
    expect(stale, "every module chunk must belong to the current build").toEqual([]);
  });

  test(`no client-side errors on ${url}`, async ({ page }) => {
    const { errors } = await load(page, url);
    expect(errors, errors.join("\n")).toEqual([]);
  });
}

// The entry must be cache-busted by its filename, never a ?v= query: Rollup emits
// cross-chunk imports back into the entry as a bare ./index.<hash>.js, so a queried
// entry URL is a second module identity for the same file.
test("the module entry is hashed in its filename, not a query", async ({
  page,
}) => {
  await page.goto(PAGES[0], { waitUntil: "domcontentloaded" });
  const src = await page
    .locator('script[type="module"][src*="web-components"]')
    .getAttribute("src");
  expect(src).toMatch(/\/js\/index\.[A-Za-z0-9_-]+\.js$/);
});

// Page chrome (tab switching, cookies, the log-explorer field filters) lives in the bundle
// but is invoked from inline attributes Lucid renders — onclick="filterByField(...)".
// A module's top-level declarations are not globals, so the
// contract is the explicit Object.assign(window, …) in page-chrome.ts.
//
// Regression guard for a real break: when that code moved out of BodyWrapper's inline
// <script> into the bundle, a stale dist left every one of these undefined and silently
// broke tab switching across the app. Nothing failed at load — the errors only appear when
// a user clicks — so asserting the globals exist is the only cheap way to catch it.
test("page-chrome publishes the globals inline handlers call", async ({
  page,
}) => {
  await page.goto(PAGES[0], { waitUntil: "networkidle" });
  const missing = await page.evaluate(() =>
    [
      "filterByField",
      "viewFieldPatterns",
      // Inline in BodyWrapper, not the bundle — the theme script needs them mid-parse.
      "setCookie",
      "getCookie",
    ].filter((n) => typeof (window as never as Record<string, unknown>)[n] !== "function"),
  );
  expect(
    missing,
    `not on window (stale web-components build?): ${missing.join(", ")}`,
  ).toEqual([]);
});

// One changed row count restyled 2,200 elements, on every page: Chrome rechecks everything under a
// `group/pg` wrapper when any `:has()` rule ends in `::placeholder` or a bare `:nth-child()`, as
// DaisyUI's form controls did. config/daisyui.mjs drops those rules, by a pattern an upgrade can outgrow.
test("a small DOM change does not restyle the page", async ({ page, browser }) => {
  await page.goto(`/p/${DEMO_PROJECT}/monitors`, { waitUntil: "networkidle" });
  await browser.startTracing(page, { categories: ["devtools.timeline", "blink.user_timing"] });
  const total = await page.evaluate(() => {
    document.body.offsetHeight;
    performance.mark("change-start");
    document.querySelector("#main-content div")!.append(document.createElement("span"));
    document.body.offsetHeight;
    performance.mark("change-end");
    return document.body.querySelectorAll("*:not(svg *)").length;
  });
  const { traceEvents } = JSON.parse((await browser.stopTracing()).toString()) as { traceEvents: { name: string; ts: number; args: { elementCount?: number } }[] };
  const at = (name: string) => traceEvents.find((e) => e.name === name)!.ts;
  const restyled = traceEvents.filter((e) => e.name === "UpdateLayoutTree" && e.ts >= at("change-start") && e.ts <= at("change-end"));
  expect(restyled.length).toBeGreaterThan(0);
  expect(Math.max(...restyled.map((e) => e.args.elementCount ?? 0))).toBeLessThan(total / 3);

  // The rules that replaced them still dim a disabled control's placeholder, wrapped or not.
  const dimmed = await page.evaluate(() => {
    document.body.insertAdjacentHTML("beforeend", '<div id="dim"><input class="input" disabled placeholder="a"><label class="input"><input disabled placeholder="b"></label><input class="input" placeholder="c"></div>');
    return [...document.querySelectorAll("#dim input")].map((i) => getComputedStyle(i, "::placeholder").opacity);
  });
  expect(dimmed.slice(0, 2)).toEqual(["0.2", "0.2"]);
  expect(dimmed[2]).not.toBe("0.2");
});

// Axis and legend text kept the colour of the theme the chart was created with: near-white on white
// after switching to light, and dark grey on dark for charts that got our registered dark theme.
test("chart text is painted in the page's text colour, before and after a theme switch", async ({ page }) => {
  await page.goto(`/p/${DEMO_PROJECT}/log_explorer`);
  // Fixed series, so there is a legend to paint whatever the project holds.
  const painted = () => page.evaluate(() => {
    const { echarts } = window as any;
    const el = document.querySelector<HTMLElement>("#log-explorer-all-traces");
    const chart = el && echarts?.getInstanceByDom(el);
    if (!chart?.getOption()?.xAxis) return ["loading"];
    const now = Date.now();
    chart.setOption({ dataset: { source: [["timestamp", "OK", "ERROR"], [now - 6e5, 5, 2], [now, 3, 1]] }, legend: { show: true, data: ["OK", "ERROR"], formatter: "{n|{name}}", textStyle: { rich: { n: { width: 40 } } } }, series: ["OK", "ERROR"].map((name) => ({ type: "bar", name, encode: { x: "timestamp", y: name } })) });
    const fills = new Set<string>();
    chart.getZr().storage.getDisplayList(true).forEach((d: any) => d.type === "tspan" && fills.add(d.style.fill));
    return [...fills];
  });
  const token = () => page.evaluate(() => {
    const ctx = document.createElement("canvas").getContext("2d", { willReadFrequently: true })!;
    ctx.fillStyle = getComputedStyle(document.body).getPropertyValue("--color-textWeak");
    ctx.fillRect(0, 0, 1, 1);
    return "#" + [...ctx.getImageData(0, 0, 1, 1).data].slice(0, 3).map((c) => c.toString(16).padStart(2, "0")).join("");
  });
  const dark = await token();
  await expect.poll(painted, { timeout: 20_000 }).toEqual([dark]);
  await page.evaluate(() => (window as any).toggleDarkMode());
  const light = await token();
  expect(light).not.toBe(dark);
  await expect.poll(painted).toEqual([light]);
});
