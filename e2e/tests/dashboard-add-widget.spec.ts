import { test, expect, Page } from "@playwright/test";
import { DEMO_PROJECT, Dash, asDemoAdmin, makeDashboard, deleteDashboard } from "./helpers";

// Covers getting a widget *onto* a dashboard, which dashboard-grid.spec.ts assumes has
// already happened. Three routes in:
//
//   1. the "Add a new widget" drawer on a dashboard,
//   2. "Copy to dashboard" from a widget that already lives on one,
//   3. "Add to dashboard" from the log explorer's chart, which belongs to no dashboard.
//
// (3) is the one that was broken: the dashboards list only becomes a picker when the
// request carries BOTH copy_widget_id and source_dashboard_id, and a log-explorer chart
// has no source dashboard. The modal opened onto an ordinary list, so clicking a row
// navigated to that dashboard instead of adding the widget — a dead end that looked like
// a working feature.

const ROOT_GRID = ".grid-stack:not(.nested-grid)";
const ROOT_ITEMS = `${ROOT_GRID} > .grid-stack-item`;

const FIXTURE = "E2E Add Widget Fixture";

/** Open this spec's own blank dashboard, creating it the first time. */
async function openFixture(page: Page): Promise<string> {
  await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
  const links = page.locator(`#main-content a[href^="/p/${DEMO_PROJECT}/dashboards/"]`, { hasText: FIXTURE });
  if ((await links.count()) === 0) {
    await page.locator('#newDashboardMdl-trigger').first().click();
    // Blank, not a template: these tests count widgets, and a template's own widgets
    // would make "did one get added?" a question about arithmetic rather than behaviour.
    await page.getByText("Blank dashboard").click();
    await page.getByRole("textbox", { name: "Dashboard name *", exact: true }).fill(FIXTURE);
    await page.getByRole("button", { name: "Create" }).first().click();
    await page.waitForURL(/\/dashboards\/[0-9a-f-]{36}/i, { timeout: 60000 });
  } else {
    await links.first().click();
    await page.waitForURL(/\/dashboards\/[0-9a-f-]{36}/i, { timeout: 20000 });
  }
  await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`, { timeout: 20000 });
  return page.url().match(/\/dashboards\/([0-9a-f-]{36})/i)![1];
}

/** Open the "Add a new widget" drawer and wait for the editor to be interactive. */
async function openWidgetDrawer(page: Page) {
  await page.locator('[aria-label="Add a new widget"]').first().click();
  await expect(page.locator("#visualizationTabs")).toBeVisible({ timeout: 20000 });
  await expect(page.getByRole("textbox", { name: "Query", exact: true })).toBeVisible();
  // "Add widget" submits a form htmx turns into a PUT built from the drawer's widgetJSON. Clicked
  // before htmx powered the swapped-in form, under load the click sent nothing and the save timed out.
  await page.waitForFunction(() => !!document.querySelector('form[data-form-mode][data-htmx-powered]') && "widgetJSON" in window);
}

test("a slow avatar does not block dashboard initialization", async ({ page }) => {
  let releaseAvatar!: () => void;
  const avatarReady = new Promise<void>((resolve) => { releaseAvatar = resolve; });
  await page.route("**/api/avatar/**", async (route) => {
    await avatarReady;
    await route.fulfill({ contentType: "image/svg+xml", body: '<svg xmlns="http://www.w3.org/2000/svg" width="32" height="32"><rect width="32" height="32" fill="red"/></svg>' });
  });
  try {
    await page.goto(`/p/${DEMO_PROJECT}/dashboards`, { waitUntil: "load", timeout: 5000 });
    await expect(page.locator("#dashboardsTableContainer")).toBeVisible();
    await expect(page.locator('img[src^="/api/avatar/"]')).toHaveAttribute("loading", "lazy");
    await expect(page.locator("[data-avatar-initials]")).toBeVisible();
    await expect(page.locator("[data-avatar-initials]")).not.toBeEmpty();
  } finally {
    releaseAvatar();
  }
});

test("dashboard templates load on opening, prefill the name and preview their own widgets", async ({ page }) => {
  await page.setViewportSize({ width: 1440, height: 900 });
  await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
  await expect(page.locator("#dashboardTemplatePreviews")).toHaveCount(0);
  const formResponse = page.waitForResponse((r) => r.url().endsWith(`/p/${DEMO_PROJECT}/dashboards/new`));
  await page.locator('#newDashboardMdl-trigger').first().click();
  expect(await (await formResponse).text()).not.toContain("<!DOCTYPE");
  await expect(page.locator("#dashboardTemplatePreviews")).toBeVisible();
  const modal = page.locator("#newDashboardMdl .modal-box");
  const preview = page.locator("#dashboardTemplatePreviews");
  const create = page.getByRole("button", { name: "Create", exact: true });
  // Measure after the open transition (scale .95 → 1), not mid-way through it.
  await modal.evaluate((el) => Promise.all(el.getAnimations().map((a) => a.finished)));
  const initial = { modal: await modal.boundingBox(), preview: await preview.boundingBox(), create: await create.boundingBox() };
  const name = page.getByRole("textbox", { name: "Dashboard name *", exact: true });
  await expect(name).toHaveValue("Blank dashboard");
  await expect(name).toBeFocused();
  await page.locator("#dashListItemParent").getByText("Nginx", { exact: true }).click();
  await expect(name).toHaveValue("Nginx");
  await expect(page.locator('#dashboardTemplatePreviews [data-template="nginx.yaml"]')).toBeVisible();
  await expect(page.locator('#dashboardTemplatePreviews [data-template="nginx.yaml"]')).toContainText("Requests");
  const selected = { modal: await modal.boundingBox(), preview: await preview.boundingBox(), create: await create.boundingBox() };
  for (const part of ["modal", "preview", "create"] as const) {
    for (const edge of ["x", "y", "width", "height"] as const) {
      expect(Math.abs(selected[part]![edge] - initial[part]![edge]), `${part} ${edge} moved`).toBeLessThan(1);
    }
  }
  await name.fill("My infrastructure");
  await page.locator("#dashListItemParent").getByText("Redis", { exact: true }).click();
  await expect(name).toHaveValue("My infrastructure");
  await expect(page.locator('#dashboardTemplatePreviews [data-template="redis.yaml"]')).toBeVisible();
  await page.keyboard.press("Escape");
  await expect(page.locator("#newDashboardMdl")).toBeHidden();
  await page.locator('#newDashboardMdl-trigger').first().click();
  await expect(name).toHaveValue("My infrastructure");
});

test("dashboard template selection stays visible and name focus ring is not clipped", async ({ page }) => {
  await page.goto(`/p/${DEMO_PROJECT}/dashboards?new=true`);
  const rows = page.locator("#dashListItemParent label");
  const apache = rows.filter({ hasText: "Apache HTTP Server" });
  await apache.click();
  await page.mouse.move(0, 0);
  const name = page.getByRole("textbox", { name: "Dashboard name *", exact: true });
  for (const [theme, width] of [["light", 1440], ["dark", 1440], ["light", 390], ["dark", 390]] as const) {
    await page.evaluate((theme) => document.body.setAttribute("data-theme", theme), theme);
    await page.setViewportSize({ width, height: 900 });
    const background = (row: HTMLElement) => getComputedStyle(row).backgroundColor;
    expect.soft(await apache.evaluate(background), `${theme} selected template`).not.toBe(await rows.first().evaluate(background));
    await name.focus();
    const clipping = await name.evaluate((input) => {
      const style = getComputedStyle(input);
      const ring = Math.max(0, parseFloat(style.outlineWidth) + parseFloat(style.outlineOffset));
      const rect = input.getBoundingClientRect();
      const clipped: string[] = [];
      for (let parent = input.parentElement; parent; parent = parent.parentElement) {
        const css = getComputedStyle(parent);
        const box = parent.getBoundingClientRect();
        if (css.overflowX !== "visible" && (rect.left - ring < box.left - 0.5 || rect.right + ring > box.right + 0.5)) clipped.push("horizontal: " + parent.className);
        if (css.overflowY !== "visible" && (rect.top - ring < box.top - 0.5 || rect.bottom + ring > box.bottom + 0.5)) clipped.push("vertical: " + parent.className);
      }
      return clipped;
    });
    expect.soft(clipping, `${theme} focus ring at ${width}px`).toEqual([]);
  }
});

test.describe("adding widgets to a dashboard", () => {
  // Every test here writes to one shared dashboard.
  test.describe.configure({ mode: "serial" });

  test("the new-widget drawer leads with a chart, not the log table", async ({ page }) => {
    await openFixture(page);
    await openWidgetDrawer(page);

    const tabs = page.locator("#visualizationTabs label[data-value]");
    await expect(tabs.first()).toBeVisible();
    const drawer = page.locator("#page-data-drawer-panel");
    await expect(drawer.locator('[aria-label="Close drawer"]:visible')).toHaveCount(1);

    await expect.poll(async () => {
      const box = await drawer.boundingBox();
      return box ? Math.abs(box.x + box.width - page.viewportSize()!.width) : Infinity;
    }, { message: "the widget drawer must settle at the right viewport edge" }).toBeLessThanOrEqual(1);

    // A dashboard widget is a chart. Logs is a full log table — the most expensive thing
    // on a dashboard and the wrong thing to offer first — so it must not lead the strip.
    const order = await tabs.evaluateAll((els) => els.map((e) => (e as HTMLElement).dataset.value));
    expect(order[0], `viz tabs led with "${order[0]}"`).not.toBe("logs");
    expect(order, "the chart types must come before logs").toEqual(
      [...order].sort((a, b) => Number(a === "logs") - Number(b === "logs")),
    );

    // ...and Logs is still offered, just not first.
    expect(order).toContain("logs");

    // The preselected tab is a chart too, so the drawer opens on a chart preview.
    const checked = await page
      .locator("#visualizationTabs input[type=radio]:checked")
      .getAttribute("value");
    expect(checked).not.toBe("logs");

    await page.setViewportSize({ width: 390, height: 844 });
    await expect(drawer.getByRole("tab", { name: "Monitors" })).toHaveCount(0);
    await expect(drawer.getByRole("checkbox", { name: "Create a monitor" })).toBeVisible();
    await drawer.getByRole("checkbox", { name: "Create a monitor" }).check();
    await expect(drawer.getByRole("button", { name: "Add widget and monitor" })).toBeVisible();
    await expect.poll(async () => {
      const heading = await drawer.getByRole("heading", { name: "Set up a monitor" }).boundingBox();
      const header = await drawer.locator(".widget-editor-header").boundingBox();
      return heading && header ? heading.y - (header.y + header.height) : -1;
    }).toBeGreaterThan(0);
    await drawer.locator('[name="alertThreshold"]').fill("7");
    // Keyboard, not a click: scrolling the drawer compacts its sticky preview, and a click aimed
    // before that layout shift can land beside the toggle (a sign-off flake).
    await drawer.getByRole("checkbox", { name: "Create a monitor" }).press("Space");
    await expect(drawer.getByRole("checkbox", { name: "Create a monitor" })).not.toBeChecked();
    await expect(drawer.getByRole("button", { name: "Add widget", exact: true })).toBeVisible();
    await expect(drawer.locator('form[id$="-alert-form"]')).toBeHidden();
    await expect(drawer.locator('#widgetAlertThreshold')).toHaveValue("7");
    await drawer.getByRole("checkbox", { name: "Create a monitor" }).check();
    await expect(drawer.locator('[name="alertThreshold"]')).toHaveValue("7");
  });

  test("a new widget saves its monitor from the same form", async ({ page, baseURL }) => {
    test.slow(); // Monitor retry, reopen, and UI teardown share the same deadline.
    await asDemoAdmin(page, baseURL!); // Alerts need a real member; the anonymous guest may not create them.
    const dash = await makeDashboard(page, `E2E New Widget Monitor ${Date.now()}`);
    try {
      await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`);
      await openWidgetDrawer(page);
      const drawer = page.locator("#page-data-drawer-panel");
      await drawer.getByRole("checkbox", { name: "Create a monitor" }).check();
      await expect(drawer.locator('form[id$="-alert-form"]')).toBeVisible();
      await drawer.getByRole("button", { name: "Add widget and monitor" }).click();
      await expect(drawer.getByText("Enter a KQL query to create a monitor.")).toBeVisible();
      await expect(drawer.locator("#filterElement .cm-content")).toBeFocused();
      await page.locator('input[placeholder="Throughput"]').fill("New widget errors");
      await page.locator("#page-data-drawer-panel #filterElement .cm-content").fill('name == "e2e-new-widget-monitor"');
      await expect(drawer.locator('[name="title"]')).toHaveCount(0);
      await drawer.locator('[name="alertThreshold"]').fill("1");
      await drawer.locator('[name="frequency"]').selectOption("10m");
      await drawer.locator('[name="timeWindow"]').selectOption("15m");
      await drawer.locator('[name="direction"]').selectOption("below");
      const alertRequest = (url: URL) => url.pathname.endsWith("/alert") && url.pathname.includes("/widgets/");
      await page.route(alertRequest, route => route.fulfill({ status: 503, body: "Temporary failure" }));
      await drawer.getByRole("button", { name: "Add widget and monitor" }).click();
      await expect(page.locator(ROOT_ITEMS).filter({ hasText: "New widget errors" })).toHaveCount(0);
      await page.unroute(alertRequest);
      await drawer.getByRole("button", { name: "Add widget and monitor" }).click();
      await expect(page.getByText("Widget monitor configured successfully")).toBeVisible();
      await expect(page.locator("#page-data-drawer")).not.toBeChecked();
      await page.goto(`/p/${DEMO_PROJECT}/monitors`);
      await expect(page.getByText(`New widget errors · ${dash.title}`, { exact: true })).toBeVisible();
      await page.getByText(`New widget errors · ${dash.title}`, { exact: true }).click();
      const widgetLink = page.getByRole("link", { name: "View widget" });
      await expect(widgetLink).toHaveAttribute("href", new RegExp(`/dashboards/${dash.id}\\?expand=`));
      await widgetLink.click();
      await expect(page).toHaveURL(new RegExp(`/dashboards/${dash.id}\\?expand=`));
      await expect(page.locator(ROOT_ITEMS).filter({ hasText: "New widget errors" })).toHaveCount(1);
      await expect(page.locator(".widget-editor")).toBeVisible();
      await page.getByRole("tab", { name: "Monitors", exact: true }).click();
      const saved = page.locator('form[id$="-alert-form"]');
      await expect(saved.locator('[name="alertThreshold"]')).toHaveValue("1.0");
      await expect(saved.locator('[name="frequency"]')).toHaveValue("10m");
      await expect(saved.locator('[name="timeWindow"]')).toHaveValue("15m");
      await expect(saved.locator('[name="direction"]')).toHaveValue("below");
    } finally {
      await deleteDashboard(page, dash);
    }
  });

  test("widget name entered after the query survives save and reload", async ({ page }) => {
    const dash = await makeDashboard(page, `E2E Widget Name ${Date.now()}`);
    try {
      await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`);
      await openWidgetDrawer(page);
      const drawer = page.locator("#page-data-drawer-panel");
      await drawer.locator("#filterElement .cm-content").fill('name == "e2e-widget-name"');
      await drawer.getByRole("textbox", { name: "Widget name" }).fill("Custom widget name");
      expect(await page.evaluate(() => (window as any).widgetJSON.title)).toBe("Custom widget name");
      await Promise.all([
        page.waitForResponse(r => r.request().method() === "PUT" && r.url().includes(dash.id) && r.status() < 400),
        drawer.getByRole("button", { name: "Add widget", exact: true }).click(),
      ]);
      await page.reload();
      const saved = page.locator(ROOT_ITEMS).filter({ hasText: "Custom widget name" });
      await expect(saved).toHaveCount(1);
      await saved.getByRole("button", { name: "Expand widget", exact: true }).click();
      const editor = page.locator("#global-data-drawer-panel");
      await editor.locator("#filterElement .cm-content").fill('name == "e2e-renamed-widget"');
      await editor.getByRole("textbox", { name: "Widget name" }).fill("Renamed widget");
      expect(await page.evaluate(() => (window as any).widgetJSON.title)).toBe("Renamed widget");
      await Promise.all([
        page.waitForResponse(r => r.request().method() === "PUT" && r.url().includes(dash.id) && r.status() < 400),
        editor.getByRole("button", { name: "Save widget" }).click(),
      ]);
      await page.reload();
      await expect(page.locator(ROOT_ITEMS).filter({ hasText: "Renamed widget" })).toHaveCount(1);
    } finally {
      await deleteDashboard(page, dash);
    }
  });

  test("AI search preserves the widget visualization and programmatic changes stay in sync", async ({ page }) => {
    await page.route("**/log_explorer/ai_search", (route) =>
      route.fulfill({
        contentType: "application/json",
        body: JSON.stringify({ query: 'level == "ERROR"', visualization_type: "timeseries" }),
      }),
    );
    await openFixture(page);
    await openWidgetDrawer(page);

    const tabs = page.locator("#visualizationTabs").last();
    await tabs.locator('label[data-value="logs"]').click();
    await expect.poll(() => page.evaluate(() => (window as any).widgetJSON.type)).toBe("logs");
    await page.locator("#ai-search-input").fill("level is error");
    await page.locator("#ai-search-input").press("Enter");
    await expect
      .poll(() => page.locator("#filterElement").last().evaluate((el: any) => el.getValue?.()))
      .toBe('level == "ERROR"');

    await expect(tabs.locator('input[value="logs"]')).toBeChecked();
    expect(await page.evaluate(() => (window as any).widgetJSON.type)).toBe("logs");

    const previewId = await page.locator("#ai-search-input").getAttribute("data-container-id");
    await page.evaluate((id) => {
      const decoy = document.createElement("div");
      decoy.id = "visualizationTabs";
      decoy.innerHTML = '<input type="radio" value="timeseries">';
      document.body.prepend(decoy);
      (window as any).handleVisualizationUpdate("timeseries", id);
    }, previewId);

    await expect(tabs.locator('input[value="timeseries"]')).toBeChecked();
    await expect.poll(() => page.evaluate(() => (window as any).widgetJSON.type)).toBe("timeseries");
  });

  test("the logs preview stays inside the preview frame", async ({ page }) => {
    await openFixture(page);
    await openWidgetDrawer(page);

    // Switching to Logs re-renders the preview as a log table. It has no natural height,
    // so it used to spill out of the bounded preview frame and cover the editor.
    await page.locator('#visualizationTabs label[data-value="logs"]').click();
    const frame = page.locator(".widget-preview-container");
    await expect(frame).toBeVisible();
    await page.waitForTimeout(3000); // the preview is an HTMX round-trip

    // Measure the frame's own scroll extent, not a child's box: the preview div is
    // `h-full`, so its *box* always matches the frame no matter how far its contents
    // spill. scrollHeight is what actually reveals the overflow.
    const fit = await frame.evaluate((e) => ({
      overflowBy: e.scrollHeight - e.clientHeight,
      clipped: getComputedStyle(e).overflowY !== "visible",
    }));

    // A few pixels are sub-pixel layout rounding; the bug was ~260px of table hanging out
    // of the box and painting over the numbered steps underneath.
    expect(fit.overflowBy, "the logs preview does not fit the widget preview frame").toBeLessThanOrEqual(4);
    // Belt and braces: even if a future log table grows again, the frame must clip rather
    // than paint over the rest of the form.
    expect(fit.clipped, "the preview frame lets its contents escape").toBe(true);

  });

  test("a log explorer chart can be added to a dashboard", async ({ page }) => {
    const dash = await makeDashboard(page, `E2E Add Target ${Date.now()}`);
    const dashId = dash.id;

    await page.goto(`/p/${DEMO_PROJECT}/log_explorer`);
    // The chart only renders for a non-logs viz; the explorer opens on Logs.
    await page.locator('#visualizationTabs label[data-value="timeseries"]').click();
    const chart = page.locator("#visualization-widget-container");
    await expect(chart).toBeVisible({ timeout: 20000 });

    await chart.locator('button[aria-label="Widget menu"]').first().click();
    // The label says "Add" here rather than "Copy": this chart lives on no dashboard, so
    // there is nothing to copy it from.
    const addItem = chart.getByText(/Add to dashboard/i);
    await expect(addItem, "the log explorer chart offers no way onto a dashboard").toBeVisible();
    await addItem.click();

    // The modal must open as a *picker*, not as the ordinary dashboards list.
    const row = page.locator("#dashboards-modal-content").getByText(dash.title).first();
    await expect(row).toBeVisible({ timeout: 20000 });
    await expect(
      page.locator('#dashboards-modal-content [role="listbox"]'),
      "the modal opened as a plain list, so picking a dashboard just navigates away",
    ).toBeVisible();

    await Promise.all([
      // The upsert carries no widget_id, which is what makes it append under a fresh id
      // instead of overwriting whatever already answers to "visualization-widget".
      page.waitForResponse(
        (r) =>
          r.request().method() === "PUT" &&
          new URL(r.url()).pathname.endsWith(`/dashboards/${dashId}`) &&
          r.status() < 400,
        { timeout: 20000 },
      ),
      row.click(),
    ]);

    // It was persisted, not just appended client-side.
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${dashId}`);
    await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`, { timeout: 20000 });
    // Assert on the widget itself rather than on a count: an empty dashboard renders a
    // placeholder grid item that goes away once it holds a real widget, so "one more than
    // before" is 1 → 1 and says nothing either way.
    //
    // The checks below are what distinguishes a persisted dashboard widget from the
    // standalone explorer chart: the upsert strips `standalone` and assigns an id of its
    // own, which is what lets gridstack adopt it and the menu offer Duplicate/Delete.
    await expect
      .poll(
        () =>
          page.$$eval(ROOT_ITEMS, (els) =>
            els
              .map((e) => {
                try {
                  return JSON.parse((e as HTMLElement).dataset.widget!);
                } catch {
                  return null;
                }
              })
              .filter((w) => w?.title === "Visualization"),
          ),
        { timeout: 20000 },
      )
      .toHaveLength(1);

    const w = (
      await page.$$eval(ROOT_ITEMS, (els) =>
        els.map((e) => JSON.parse((e as HTMLElement).dataset.widget!)),
      )
    ).find((x: any) => x.title === "Visualization");
    expect(w.standalone ?? null).toBeNull();
    expect(w.id).not.toBe("visualization-widget");
    expect(w.type).toBe("timeseries");
    expect(w._dashboard_id).toBe(dashId);

    await deleteDashboard(page, dash);
  });

  test("a widget is saved from the drawer, then copied to another dashboard", async ({ page }) => {
    test.slow(); // Two dashboard lifecycles plus a drawer save; ran out of time while sign-off built the image.
    // The other half of the picker: a widget that already lives on a dashboard is copied
    // across by id rather than sent as JSON. Both branches render from the same rowAttrs,
    // so this is what stops a change to one from silently breaking the other.
    const source = await makeDashboard(page, `E2E Copy Source ${Date.now()}`);
    const target = await makeDashboard(page, `E2E Copy Target ${Date.now()}`);

    // Save a widget out of the "Add a new widget" drawer — the drawer's own write path,
    // which nothing else covers.
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${source.id}`);
    await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`, { timeout: 20000 });
    await openWidgetDrawer(page);
    const widgetTitle = "Copied Widget";
    const titleInput = page.locator('input[placeholder="Throughput"]');
    await titleInput.fill(widgetTitle);
    await expect(titleInput).toHaveValue(widgetTitle);
    const submitButton = page.locator('button[type="submit"][form]').filter({ hasText: "Add widget" }).first();
    await expect(submitButton).toBeVisible();
    await Promise.all([
      page.waitForResponse(
        (r) => r.request().method() === "PUT" && r.url().includes(source.id) && r.status() < 400,
        { timeout: 60000 },
      ),
      submitButton.click(),
    ]);

    // The PUT returns a complete grid item. It must be adopted directly rather than
    // inserted as another item's content; the latter leaves a visibly collapsed card
    // until refresh even though persistence succeeded.
    let saved = page.locator(ROOT_ITEMS).filter({ hasText: widgetTitle }).first();
    await expect(saved, "the drawer's Add widget action did not persist the widget").toBeVisible({
      timeout: 20000,
    });
    const inserted = await saved.evaluate((el) => {
      const gridItem = el as HTMLElement & { gridstackNode?: { h?: number } };
      return {
        height: gridItem.getBoundingClientRect().height,
        rows: gridItem.gridstackNode?.h,
        nestedItems: gridItem.querySelectorAll(":scope > .grid-stack-item-content > .grid-stack-item").length,
      };
    });
    expect(inserted.rows).toBe(3);
    expect(inserted.height, "the newly inserted widget is collapsed").toBeGreaterThan(150);
    expect(inserted.nestedItems, "the response was nested inside a second grid item").toBe(0);

    // A reload still proves the same widget was persisted, rather than only inserted in
    // the live grid by the response handler.
    await page.reload();
    await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`, { timeout: 20000 });
    saved = page.locator(ROOT_ITEMS).filter({ hasText: widgetTitle }).first();
    await expect(saved).toBeVisible({ timeout: 20000 });

    // Now copy it across. This widget *is* on a dashboard, so the menu offers "Copy".
    await saved.locator('button[aria-label="Widget menu"]').first().click();
    const copyItem = saved.getByText("Copy to dashboard");
    await expect(copyItem).toBeVisible();
    await copyItem.click();

    const row = page.locator("#dashboards-modal-content").getByText(target.title).first();
    await expect(row).toBeVisible({ timeout: 20000 });
    await Promise.all([
      page.waitForResponse(
        (r) =>
          r.url().includes(`/dashboards/${target.id}/widgets/`) &&
          r.url().includes("/duplicate") &&
          r.url().includes(`source_dashboard_id=${source.id}`) &&
          r.status() < 400,
        { timeout: 20000 },
      ),
      row.click(),
    ]);

    // It landed on the target and stayed on the source — a copy, not a move.
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${target.id}`);
    await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`, { timeout: 20000 });
    await expect(page.locator(ROOT_ITEMS).filter({ hasText: widgetTitle })).toHaveCount(1, {
      timeout: 20000,
    });
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${source.id}`);
    await page.waitForSelector(`${ROOT_GRID}.grid-stack-initialized`, { timeout: 20000 });
    await expect(page.locator(ROOT_ITEMS).filter({ hasText: widgetTitle })).toHaveCount(1, {
      timeout: 20000,
    });

    await deleteDashboard(page, source);
    await deleteDashboard(page, target);
  });
});

test("a dashboard needing a variable asks for it instead of covering itself", async ({ page }) => {
  // Endpoint Analytics reports on one endpoint at a time, so its `host` variable is
  // genuinely required — there is no all-endpoints rendering of it. What was wrong was
  // the shape of the ask: a full-screen picker over a grid whose widgets had all run
  // with the variable interpolated to '' and were reporting "no data in the selected
  // time range". Dismissing it left that as the entire page.
  const title = `E2E Variable Prompt ${Date.now()}`;
  await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
  await page.locator('#newDashboardMdl-trigger').first().click();
  await page.getByText("Endpoint Analytics").first().click();
  await page.locator('input[name="title"]').first().fill(title);
  await page.getByRole("button", { name: "Create" }).first().click();
  await page.waitForURL(/\/dashboards\/[0-9a-f-]{36}/i, { timeout: 60000 });
  const dash = {
    id: page.url().match(/\/dashboards\/([0-9a-f-]{36})/i)![1],
    title,
  };

  // The ask is the page, not something on top of it.
  await expect(page.locator(".var-picker-backdrop")).toHaveCount(0);
  await expect(page.locator(".var-picker-page, .var-picker-none").first()).toBeVisible({
    timeout: 20000,
  });
  await expect(page.getByText(/Select Domain/i).first()).toBeVisible();

  // And no widget ran. This is the half that made the old page a lie: a chart that
  // says "no data" is a claim about the data, not a prompt.
  await expect(page.locator(ROOT_ITEMS)).toHaveCount(0);
  await expect(page.getByText("No events match in the selected time range")).toHaveCount(0);

  await deleteDashboard(page, dash);
});


test("dashboard teams default to @everyone and support bulk add and removal", async ({ page, baseURL }) => {
  test.slow(); // Two dashboard lifecycles plus three bulk team changes; ran out of time under sign-off load.
  await asDemoAdmin(page, baseURL!);
  const title = `E2E Teams ${Date.now()}`;
  for (const suffix of ["A", "B"]) await makeDashboard(page, `${title} ${suffix}`);
  const team = `e2e-team-${Date.now()}`;
  await page.goto(`/p/${DEMO_PROJECT}/manage_teams`);
  await page.getByText("New Team", { exact: true }).click();
  const teamName = page.locator('[name="teamName"]');
  const teamHandle = page.locator('[name="teamHandle"]');
  await expect(teamName).toBeFocused();
  await teamName.fill(team);
  await expect(teamName).toHaveValue(team);
  await teamHandle.fill(team);
  await expect(teamHandle).toHaveValue(team);
  await expect(teamName).toHaveValue(team);
  await page.getByRole("button", { name: "Create Team", exact: true }).click();
  await expect(page.getByRole("link", { name: team, exact: true })).toBeVisible();
  await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
  const rows = page.getByRole("row").filter({ has: page.getByRole("link", { name: title }) });
  await expect(rows).toHaveCount(2);
  for (const row of await rows.all()) await expect(row.getByText("@everyone", { exact: true }).filter({ visible: true })).toBeVisible();
  await expect(page.getByRole("button", { name: "Manage teams", exact: true })).toBeHidden();
  for (const checkbox of await rows.getByRole("checkbox").all()) await checkbox.check();
  page.once("dialog", dialog => dialog.dismiss());
  await page.getByRole("button", { name: "Delete", exact: true }).click();
  await expect(rows).toHaveCount(2);
  const picker = page.getByRole("group", { name: "Teams", exact: true });
  const operations: [string, string, string[]][] = [
    ["Add teams", `@${team}`, ["@everyone", `@${team}`]],
    ["Add teams", `@${team}`, ["@everyone", `@${team}`]],
    ["Remove teams", "@everyone", [`@${team}`]],
    ["Remove teams", `@${team}`, []],
    ["Add teams", "@everyone", ["@everyone"]],
  ];
  for (const [action, handle, expected] of operations) {
    for (const checkbox of await rows.getByRole("checkbox").all()) await checkbox.check();
    await page.getByRole("button", { name: "Manage teams", exact: true }).press("Enter");
    await expect(picker.getByRole("checkbox").first()).toHaveAccessibleName("@everyone");
    await expect(picker.getByRole("checkbox").first()).toBeInViewport();
    await page.getByRole("button", { name: action, exact: true }).click();
    await expect(page.getByText("Select at least one team", { exact: true })).toBeVisible();
    await picker.getByRole("checkbox", { name: handle, exact: true }).check();
    await page.getByRole("button", { name: action, exact: true }).click();
    await expect(picker).toBeHidden();
    await page.reload();
    for (const row of await rows.all()) {
      for (const handle of ["@everyone", `@${team}`]) {
        await expect(row.getByText(handle, { exact: true }).filter({ visible: true })).toHaveCount(expected.includes(handle) ? 1 : 0);
      }
    }
  }
  for (const checkbox of await rows.getByRole("checkbox").all()) await checkbox.check();
  page.once("dialog", dialog => dialog.accept());
  await page.getByRole("button", { name: "Delete", exact: true }).click();
  await expect(rows).toHaveCount(0);
  // Deleting redirects, and the toast used to go with the page it was sent to.
  await expect(page.locator("#toastsParent").getByText("Selected dashboards were deleted successfully")).toBeVisible();
  expect(await page.evaluate(() => sessionStorage.getItem("monoscope:redirect-toasts"))).toBeNull();
});

test("dashboard team requests show progress and retain choices after failures", async ({ page }) => {
  const dashboard = await makeDashboard(page, `E2E Team Requests ${Date.now()}`);
  try {
    await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
    await page.getByRole("checkbox", { name: `Select ${dashboard.title}`, exact: true }).check();
    await page.getByRole("button", { name: "Manage teams", exact: true }).click();
    const picker = page.locator("#dashboard-teams");
    const everyone = picker.getByRole("checkbox", { name: "@everyone", exact: true });
    await everyone.check();
    for (const [action, pending] of [["Add teams", "Adding…"], ["Remove teams", "Removing…"]]) {
      for (const failure of ["server", "network"]) {
        let release!: () => void;
        const held = new Promise<void>(resolve => { release = resolve; });
        await page.route("**/bulk_action/*", async route => {
          await held;
          if (failure === "server") await route.fulfill({ status: 500, body: "Unavailable" });
          else await route.abort("failed");
        });
        try {
          await picker.getByRole("button", { name: action, exact: true }).click();
          await expect(picker.getByRole("button", { name: pending, exact: true })).toBeDisabled();
          for (const button of await picker.getByRole("button").all()) await expect(button).toBeDisabled();
          await expect(picker.getByRole("alert")).toBeHidden();
        } finally {
          release();
        }
        await expect(picker.getByRole("alert")).toContainText("Try again");
        await expect(everyone).toBeChecked();
        for (const button of await picker.getByRole("button").all()) await expect(button).toBeEnabled();
        await page.unroute("**/bulk_action/*");
      }
    }
    await page.route("**/bulk_action/*", route => route.fulfill({ status: 204 }));
    await picker.getByRole("button", { name: "Add teams", exact: true }).click();
    await expect(picker.getByRole("alert")).toBeHidden();
    await expect(picker.getByRole("button", { name: "Add teams", exact: true })).toBeEnabled();
  } finally {
    await deleteDashboard(page, dashboard);
  }
});

test("dashboard team selection has names, counts, and searchable choices", async ({ page }) => {
  const dashboards: Dash[] = [];
  try {
    for (const suffix of ["A", "B"]) dashboards.push(await makeDashboard(page, `E2E Team Selection ${Date.now()} ${suffix}`));
    await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
    const checkboxes = page.locator(".bulkactionItemCheckbox");
    for (const row of await page.getByRole("row").filter({ has: checkboxes }).all()) {
      const title = await row.getByRole("link").first().innerText();
      await expect(row.getByRole("checkbox")).toHaveAccessibleName(`Select ${title}`);
    }
    await checkboxes.nth(0).check();
    await checkboxes.nth(1).check();
    await expect(page.getByText("2 selected", { exact: true })).toBeVisible();
    await page.getByRole("button", { name: "Manage teams", exact: true }).click();
    const picker = page.locator("#dashboard-teams");
    await expect(picker.getByRole("heading", { name: "Teams for 2 dashboards", exact: true })).toBeVisible();
    const search = picker.getByRole("searchbox", { name: "Find a team", exact: true });
    await search.fill("  EVERYONE  ");
    await expect(picker.getByRole("checkbox")).toHaveCount(1);
    await picker.getByRole("checkbox", { name: "@everyone", exact: true }).check();
    await search.fill("no-such-team");
    await expect(picker.getByText("No teams match your search.", { exact: true })).toBeVisible();
    await search.fill("");
    await expect(picker.getByRole("checkbox").first()).toBeChecked();
    await page.keyboard.press("Escape");
    await checkboxes.nth(1).uncheck();
    await expect(page.getByText("1 selected", { exact: true })).toBeVisible();
    await page.getByRole("button", { name: "Manage teams", exact: true }).click();
    await expect(picker.getByRole("heading", { name: "Teams for 1 dashboard", exact: true })).toBeVisible();
    await page.keyboard.press("Escape");
    await page.getByRole("checkbox", { name: "Select All", exact: true }).check();
    await expect(page.getByText(`${await checkboxes.count()} selected`, { exact: true })).toBeVisible();
    await page.getByRole("checkbox", { name: "Select All", exact: true }).uncheck();
    await expect(page.getByRole("button", { name: "Manage teams", exact: true })).toBeHidden();
  } finally {
    for (const dashboard of dashboards) await deleteDashboard(page, dashboard);
  }
});

test("dashboard team actions remain reachable on mobile", async ({ page }) => {
  await page.setViewportSize({ width: 390, height: 844 });
  await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
  await page.locator(".bulkactionItemCheckbox").first().check();
  await page.getByRole("button", { name: "Manage teams", exact: true }).click();
  await expect(page.locator("#dashboard-teams")).toBeInViewport({ ratio: 1 });
  await expect(page.getByRole("button", { name: "Remove teams", exact: true })).toBeInViewport({ ratio: 1 });
  for (const target of await page.locator("#dashboard-teams button, #dashboard-teams label").all()) {
    expect(await target.evaluate(el => (el as HTMLElement).offsetHeight)).toBeGreaterThanOrEqual(44);
  }
  await page.keyboard.press("Escape");
  await expect(page.locator("#dashboard-teams")).toBeHidden();
});

async function openWidgetMonitor(page: Page, dash: Dash) {
  await page.goto(`/p/${DEMO_PROJECT}/dashboards/${dash.id}`);
  await page.locator(ROOT_ITEMS).filter({ hasText: "Request Rate" }).getByRole("button", { name: "Expand widget", exact: true }).click();
  await page.getByRole("tab", { name: "Monitors", exact: true }).click();
  return page.locator('form[id$="-alert-form"]');
}

test("widget thresholds save from Edit and remain visible in Monitors", async ({ page }) => {
  test.slow(); // Two saves, each followed by a full reload of the drawer.
  const dash = await makeDashboard(page, `E2E Widget Thresholds ${Date.now()}`, "Apache HTTP Server");
  try {
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${dash.id}`);
    await page.locator(ROOT_ITEMS).filter({ hasText: "Request Rate" }).getByRole("button", { name: "Expand widget", exact: true }).click();
    const editor = page.locator(".widget-editor");
    await expect(editor.locator(".widget-preview-container")).toBeVisible();
    await editor.getByRole("tab", { name: "Edit", exact: true }).click();
    await expect(editor.locator(".widget-preview-container")).toBeVisible();
    await expect(editor.getByText("Chart thresholds", { exact: true })).toBeVisible();
    await editor.getByText("Chart thresholds", { exact: true }).click();
    await editor.getByRole("button", { name: "Hide AI input" }).click();
    const reopenAi = editor.locator('label[for="ai-search-chkbox"]').filter({ hasText: "Ask AI" });
    await expect(reopenAi).toBeVisible();
    await reopenAi.click();
    await expect(editor.getByRole("textbox", { name: "Describe the events to find" })).toBeVisible();
    await editor.getByRole("textbox", { name: "Measurement unit" }).fill("requests/s");
    await editor.getByRole("spinbutton", { name: "Warning threshold" }).fill("7.5");
    await editor.getByRole("spinbutton", { name: "Alert threshold" }).fill("10");
    await expect(editor.getByRole("spinbutton", { name: "Warning threshold" })).toHaveValue("7.5");
    const [saveResponse] = await Promise.all([
      page.waitForResponse(r => r.request().method() === "PUT" && r.url().includes(`/dashboards/${dash.id}`) && r.ok()),
      editor.getByRole("button", { name: "Save widget" }).click(),
    ]);
    expect(saveResponse.request().postDataJSON().unit).toBe("requests/s");
    expect(saveResponse.request().postDataJSON().warning_threshold).toBe(7.5);
    await page.reload();
    await expect(page.locator(".widget-editor")).toBeVisible();
    await editor.getByRole("tab", { name: "Edit", exact: true }).click();
    await expect(editor.getByRole("textbox", { name: "Measurement unit" })).toHaveValue("requests/s");
    await expect(editor.getByRole("spinbutton", { name: "Warning threshold" })).toHaveValue("7.5");
    await expect(editor.getByRole("spinbutton", { name: "Alert threshold" })).toHaveValue("10.0");
    await expect(editor.locator(".widget-preview-container")).toBeVisible();
    await editor.getByRole("tab", { name: "Monitors", exact: true }).click();
    await expect(editor.getByText("No monitor", { exact: true })).toBeVisible();
    await expect(editor.locator('[name="alertThreshold"]')).toHaveValue("10.0");
    await expect(editor.locator('[name="warningThreshold"]')).toHaveValue("7.5");
    await editor.getByRole("tab", { name: "Edit", exact: true }).click();
    await editor.getByRole("spinbutton", { name: "Warning threshold" }).fill("");
    await Promise.all([
      page.waitForResponse(r => r.request().method() === "PUT" && r.url().includes(`/dashboards/${dash.id}`) && r.ok()),
      editor.getByRole("button", { name: "Save widget" }).click(),
    ]);
    await page.reload();
    await expect(page.locator(".widget-editor")).toBeVisible();
    await editor.getByRole("tab", { name: "Edit", exact: true }).click();
    await expect(editor.getByRole("spinbutton", { name: "Warning threshold" })).toBeEmpty();
  } finally {
    await deleteDashboard(page, dash);
  }
});

test("widget preview stays visible and compacts as the mobile drawer scrolls", async ({ page }) => {
  const dash = await makeDashboard(page, `E2E Sticky Widget ${Date.now()}`, "Apache HTTP Server");
  try {
    await page.setViewportSize({ width: 390, height: 700 });
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${dash.id}`);
    await page.locator(ROOT_ITEMS).filter({ hasText: "Request Rate" }).getByRole("button", { name: "Expand widget", exact: true }).click();
    const editor = page.locator(".widget-editor");
    const panel = page.locator("#global-data-drawer-panel");
    const preview = editor.locator(".widget-preview-container");
    const fullHeight = (await preview.boundingBox())!.height;
    await panel.evaluate(el => { el.scrollTop = 500; });
    await expect(editor).toHaveClass(/is-compact/);
    await expect.poll(async () => (await preview.boundingBox())!.height).toBeLessThan(fullHeight);
    await expect.poll(async () => editor.locator(".widget-preview-heading").evaluate(el => el.getBoundingClientRect().height)).toBe(0);
    const save = editor.getByRole("button", { name: "Save widget" });
    await expect(save).toBeInViewport();
    expect((await save.boundingBox())!.y).toBeLessThan((await preview.boundingBox())!.y);
    await panel.evaluate(el => { el.scrollTop = 0; });
    await expect(editor).not.toHaveClass(/is-compact/);
    await editor.getByRole("tab", { name: "Monitors", exact: true }).click();
    await expect(editor).not.toHaveClass(/is-compact/);
    expect((await preview.boundingBox())!.height).toBe(fullHeight);
  } finally {
    await deleteDashboard(page, dash);
  }
});

test("widget preview compacts when a desktop drawer has a short scroll range", async ({ page }) => {
  test.slow(); // The scroll range only exists once the drawer's widget data has rendered.
  const dash = await makeDashboard(page, `E2E Desktop Sticky Widget ${Date.now()}`, "Overview");
  try {
    await page.setViewportSize({ width: 2048, height: 700 });
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${dash.id}`);
    await page.locator(ROOT_ITEMS).filter({ hasText: "HTTP Errors (4xx & 5xx) - Incoming" }).getByRole("button", { name: "Expand widget", exact: true }).click();
    const editor = page.locator(".widget-editor");
    const panel = page.locator("#global-data-drawer-panel");
    await expect(editor).toBeVisible();
    await expect.poll(async () => panel.evaluate(el => el.scrollHeight - el.clientHeight), { timeout: 20000 }).toBeGreaterThan(0);
    await expect.poll(async () => panel.evaluate(el => el.scrollHeight - el.clientHeight), { timeout: 20000 }).toBeLessThan(180);
    await panel.evaluate(el => { el.scrollTop = 500; });
    await expect(editor).toHaveClass(/is-compact/);
    await expect(editor.locator(".widget-preview-heading")).toHaveJSProperty("offsetHeight", 0);
    await expect.poll(async () => panel.evaluate(el => el.scrollTop)).toBeGreaterThan(0);
    await panel.evaluate(el => { el.scrollTop = 0; });
    await expect(editor).not.toHaveClass(/is-compact/);
    await page.setViewportSize({ width: 2048, height: 900 });
    await expect.poll(async () => panel.evaluate(el => el.scrollHeight - el.clientHeight), { timeout: 20000 }).toBeGreaterThan(0);
    await panel.evaluate(el => { el.scrollTop = 500; });
    await expect(editor).toHaveClass(/is-compact/);
    await expect.poll(async () => panel.evaluate(el => el.scrollTop)).toBeGreaterThan(0);
    expect(await panel.evaluate(async el => {
      for (let frame = 0; frame < 12; frame++) {
        await new Promise(requestAnimationFrame);
        if (!el.querySelector('.widget-editor')?.classList.contains('is-compact') || el.scrollTop === 0) return false;
      }
      return true;
    })).toBe(true);
  } finally {
    await deleteDashboard(page, dash);
  }
});

test("widget monitors persist independently across dashboards and reopen with saved settings", async ({ page, baseURL }) => {
  await asDemoAdmin(page, baseURL!);
  // Two dashboard lifecycles with repeated navigation to verify persistence; exceeded even slow()'s
  // 90s while sign-off compiled the image alongside.
  test.setTimeout(180_000);
  const dashboards: Dash[] = [];
  for (const suffix of ["A", "B"]) {
    const title = `E2E Widget Monitor ${Date.now()} ${suffix}`;
    const dash = await makeDashboard(page, title, "Apache HTTP Server");
    dashboards.push(dash);
    await openWidgetMonitor(page, dash);
    await page.getByRole("tab", { name: "Edit", exact: true }).click();
    await page.getByText("Chart thresholds", { exact: true }).click();
    await page.getByRole("spinbutton", { name: "Alert threshold" }).fill("10");
    await Promise.all([
      page.waitForResponse(r => r.request().method() === "PUT" && r.url().includes(`/dashboards/${dash.id}`) && r.ok()),
      page.getByRole("button", { name: "Save widget" }).click(),
    ]);
    const form = await openWidgetMonitor(page, dash);
    await expect(form.locator('[name="title"]')).toHaveCount(0);
    await expect(form.locator('label:has-text("@everyone") input[name="teams"]')).toBeChecked();
    await expect(form.getByRole("checkbox", { name: "Send to all team members" })).toHaveCount(0);
    await expect(form.locator('[name="alertThreshold"]')).toHaveValue("10.0");
    await form.getByText("Notification Settings", { exact: true }).click();
    await form.getByText("Advanced notification settings", { exact: true }).click();
    await form.locator('[name="notifyAfter"]').selectOption("10m");
    await form.getByRole("button", { name: "Create monitor", exact: true }).click();
    await expect(page.getByText("Widget monitor configured successfully")).toBeVisible();
  }
  await page.goto(`/p/${DEMO_PROJECT}/monitors`);
  for (const dash of dashboards) await expect(page.getByText(`Request Rate · ${dash.title}`, { exact: true })).toBeVisible();
  const form = await openWidgetMonitor(page, dashboards[0]);
  await expect(page.getByText("Active monitor", { exact: true })).toBeVisible();
  await page.getByRole("button", { name: "Pause monitor" }).click();
  await expect(page.getByText("Paused monitor", { exact: true })).toBeVisible();
  await page.getByRole("button", { name: "Resume monitor" }).click();
  await expect(page.getByText("Active monitor", { exact: true })).toBeVisible();
  await expect(form.getByRole("button", { name: "Save monitor", exact: true })).toBeVisible();
  await expect(form.locator('[name="title"]')).toHaveCount(0);
  await expect(form.locator('label:has-text("@everyone") input[name="teams"]')).toBeChecked();
  await expect(form.locator('[name="alertThreshold"]')).toHaveValue("10.0");
  await expect(form.locator('[name="notifyAfterCheck"]')).toBeChecked();
  await expect(form.locator('[name="notifyAfter"]')).toHaveValue("10m");
  await page.getByRole("tab", { name: "Edit", exact: true }).click();
  await page.getByRole("spinbutton", { name: "Alert threshold" }).fill("15");
  await Promise.all([
    page.waitForResponse(r => r.request().method() === "PUT" && r.url().includes(`/dashboards/${dashboards[0].id}`) && r.ok()),
    page.getByRole("button", { name: "Save widget" }).click(),
  ]);
  await expect(page.getByText("Widget and monitor updated successfully")).toBeVisible();
  await openWidgetMonitor(page, dashboards[0]);
  await expect(form.locator('[name="alertThreshold"]')).toHaveValue("15.0");
  const widgetId = await form.locator('[name="widgetId"]').inputValue();
  const widget = await page.locator(`[id="${widgetId}_widgetEl"]`).getAttribute("data-widget");
  expect(JSON.parse(widget!).alert_threshold).toBe(15);
  await page.getByRole("button", { name: "Remove monitor", exact: true }).click();
  await expect(page.getByText("Monitor removed from widget")).toBeVisible();
  await openWidgetMonitor(page, dashboards[0]);
  await expect(page.getByText("No monitor", { exact: true })).toBeVisible();
  await openWidgetMonitor(page, dashboards[1]);
  await expect(form.locator('[name="alertThreshold"]')).toHaveValue("10.0");
  await expect(form.getByRole("button", { name: "Save monitor", exact: true })).toBeVisible();
});

// Regressions from one bug report, all on a tabbed template (root `widgets: []`): the list
// counted 0 widgets and clipped rows below the fold, unstarred stars were invisible until
// hover, and the expand drawer saved edits to the root list, so a rename silently vanished.
test("a tabbed dashboard lists its widgets and keeps a rename made in the widget drawer", async ({ page }) => {
  test.slow();
  const dash = await makeDashboard(page, `E2E Tabbed ${Date.now()}`, "Overview");

  await page.setViewportSize({ width: 1280, height: 360 });
  await page.goto(`/p/${DEMO_PROJECT}/dashboards`);
  const row = page.locator("#dashboardsTable tbody tr", { hasText: dash.title });
  expect(Number(await row.locator("td").last().innerText())).toBeGreaterThan(0);
  await expect(row.getByRole("button", { name: "Add dashboard to favorites" })).toHaveCSS("opacity", "1");
  const lastRow = page.locator("#dashboardsTable tbody tr").last();
  await page.locator("#main-content").hover();
  await page.mouse.wheel(0, 5000);
  await expect.poll(async () => (await lastRow.boundingBox())!.y + (await lastRow.boundingBox())!.height).toBeLessThanOrEqual(360);

  // Escape used to be heard only by the hidden toggle, never by the focused modal content.
  await page.locator('#newDashboardMdl-trigger').first().click();
  await expect(page.locator("#newDashboardMdl")).toBeVisible();
  await page.keyboard.press("Escape");
  await expect(page.locator("#newDashboardMdl")).toBeHidden();

  await page.setViewportSize({ width: 1440, height: 900 });
  await page.goto(`/p/${DEMO_PROJECT}/dashboards/${dash.id}`);
  // Tab links used to carry the server-rendered range, so a range picked here reset on switch.
  await page.locator("#n-currentRange").click();
  await page.locator("#n-timepicker-popover button", { hasText: "Last 24 hours" }).click();
  await page.getByRole("tab", { name: "Service", exact: true }).click();
  await expect(page).toHaveURL(/\/tab\/service\?.*since=24H/);
  await page.getByRole("tab", { name: "Logs", exact: true }).click();
  await page.getByRole("button", { name: "Expand widget", exact: true }).first().click();
  const logsWidgetId = new URL(page.url()).searchParams.get("expand");
  expect(logsWidgetId).toBeTruthy();
  await page.goto(`/p/${DEMO_PROJECT}/dashboards/${dash.id}?expand=${encodeURIComponent(logsWidgetId!)}`);
  await expect(page).toHaveURL(new RegExp(`/tab/logs\\?expand=${logsWidgetId}`));
  await expect(page.locator(`[id="${logsWidgetId}_widgetEl"]`)).toBeVisible();
  await page.locator('.widget-editor [aria-label="Close drawer"]').click();
  await page.getByRole("tab", { name: "Overview", exact: true }).click();
  await expect(page.locator("#dashboard-tabs-content")).toContainText("Golden Signals");

  await page.getByRole("button", { name: "Expand widget", exact: true }).first().click();
  await page.getByRole("tab", { name: "Edit", exact: true }).click();
  const editor = page.locator(".widget-editor");
  // The log explorer's timeline/monitor toggles did nothing here; the Monitors tab owns alerts.
  await expect(editor.getByText("Hide timeline")).toHaveCount(0);
  const renamed = `Renamed ${Date.now()}`;
  await editor.getByRole("textbox", { name: "Widget name" }).fill(renamed);
  await Promise.all([
    page.waitForResponse((r) => r.request().method() === "PUT" && r.url().includes("tab=") && r.ok()),
    editor.getByRole("button", { name: "Save widget" }).click(),
  ]);
  await page.reload();
  await expect(page.getByText(renamed).first()).toBeVisible();

  // The reload keeps ?expand=, so the drawer reopens on the same widget.
  await page.getByRole("tab", { name: "Edit", exact: true }).click();
  await deleteDashboard(page, dash);
});
