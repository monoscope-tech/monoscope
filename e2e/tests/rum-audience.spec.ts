import { test, expect } from "@playwright/test";
import { DEMO_PROJECT, asDemoAdmin, mirrorToTf, sql } from "./helpers";

test("audience groups filter sessions, search users, and persist dashboard views", async ({ page, baseURL }) => {
  await asDemoAdmin(page, baseURL!); // Saved views are shared state: the anonymous guest may not write them.
  const app = `e2e-rum-audience-${Date.now()}`;
  const segment = `${app} Mobile Safari`;
  const cleanup = () => sql(`DELETE FROM otel_logs_and_spans WHERE project_id='${DEMO_PROJECT}' AND resource___service___name='${app}'; UPDATE projects.dashboards SET saved_views=ARRAY(SELECT v FROM unnest(saved_views) v WHERE v->>'name' <> '${segment}') WHERE project_id='${DEMO_PROJECT}' AND base_template='rum.yaml';`);
  sql(`INSERT INTO otel_logs_and_spans (project_id,summary,name,timestamp,start_time,end_time,resource___service___name,resource___user_agent___original,attributes___session___id,attributes___user___id,attributes___user___email,attributes___exception___type)
    VALUES
      ('${DEMO_PROJECT}',ARRAY['RUM audience'],'documentLoad',now(),now(),now(),'${app}','iPhone Mobile Safari/604','${app}-alice','alice','alice@example.com',NULL),
      ('${DEMO_PROJECT}',ARRAY['RUM audience'],'browser error',now(),now(),now(),'${app}','iPhone Mobile Safari/604','${app}-alice','alice','alice@example.com','TypeError'),
      ('${DEMO_PROJECT}',ARRAY['RUM audience'],'documentLoad',now(),now(),now(),'${app}','Windows Chrome/151 Safari/537','${app}-bob','bob','bob@example.com',NULL),
      ('${DEMO_PROJECT}',ARRAY['RUM audience'],'documentLoad',now(),now(),now(),'${app}',NULL,'${app}-anonymous',NULL,NULL,NULL);`);
  mirrorToTf("otel_logs_and_spans", `project_id='${DEMO_PROJECT}' AND resource___service___name='${app}'`);
  try {
    const errors: string[] = [];
    page.on("pageerror", error => errors.push(error.message));
    page.on("console", message => { if (message.type() === "error" && /SyntaxError|parse error/i.test(message.text())) errors.push(message.text()); });
    await page.goto(`/p/${DEMO_PROJECT}/rum?tab=audience&var-app=${app}&since=1H`);
    const toolbar = page.locator("#dashboard-views");
    const views = toolbar.getByRole("button", { name: /^Saved views/ });
    await expect(views).toBeVisible();
    const browsers = page.getByRole("table").filter({ has: page.getByRole("columnheader", { name: "Browser", exact: true }) });
    const systems = page.getByRole("table").filter({ has: page.getByRole("columnheader", { name: "Operating system", exact: true }) });
    await expect(browsers.getByText("Unknown", { exact: true })).toBeVisible();
    await expect(browsers.locator("tbody tr").filter({ hasText: "Safari" })).toContainText("100 %");
    for (const width of [1920, 1280, 390]) {
      await page.setViewportSize({ width, height: 1000 });
      await expect.poll(async () => {
        const [browser, system] = await Promise.all([browsers.boundingBox(), systems.boundingBox()]);
        return !!browser && !!system && (width === 1920 ? Math.abs(browser.y - system.y) < 3 : system.y > browser.y + browser.height);
      }).toBe(true);
      for (const table of [browsers, systems]) {
        expect(await table.evaluate(el => el.getBoundingClientRect().right <= innerWidth && el.scrollWidth <= el.clientWidth + 1)).toBe(true);
      }
    }
    await page.setViewportSize({ width: 1280, height: 1000 });
    await page.locator("[data-widget]").filter({ has: page.getByText("Identified users", { exact: true }) }).scrollIntoViewIfNeeded();
    const users = page.getByRole("table").filter({ has: page.getByRole("columnheader", { name: "User", exact: true }) });
    await expect(users.getByRole("link", { name: "alice@example.com" })).toBeVisible();
    await page.getByRole("searchbox", { name: "Search Identified users" }).fill("bob");
    await expect(users.locator("tbody tr").filter({ visible: true })).toHaveCount(1);
    await expect(users.locator("tbody tr").filter({ visible: true })).toContainText("bob@example.com");
    await page.getByRole("searchbox", { name: "Search Identified users" }).fill("");
    await expect(users.locator("tbody tr").filter({ visible: true })).toHaveCount(2);
    const safari = browsers.locator("tbody tr").filter({ hasText: "Safari" });
    await safari.focus();
    await safari.press("Enter");
    await expect(page).toHaveURL(/var-browser=Safari/);
    await views.click();
    await toolbar.getByLabel("View name").fill(segment);
    await toolbar.getByRole("button", { name: "Save view", exact: true }).click();
    await expect(views).toHaveAccessibleName(`Saved views: ${segment}`);
    await page.reload();
    await expect(views).toHaveAccessibleName(`Saved views: ${segment}`);
    await page.getByRole("tab", { name: "Errors", exact: true }).click();
    await expect(page).toHaveURL(/\/tab\/errors/);
    await expect(page).toHaveURL(/var-browser=Safari/);
    await page.getByRole("tab", { name: "Audience", exact: true }).click();
    await users.getByRole("link", { name: "alice@example.com" }).click();
    await expect(page).toHaveURL(/viz_type=sessions/);
    expect(new URL(page.url()).searchParams.get("query")).toContain("alice");
    expect(errors).toEqual([]);
  } finally { cleanup(); }
});

test("saved views work on custom dashboards across tabs and retain the time range", async ({ page, baseURL }) => {
  await asDemoAdmin(page, baseURL!); // Saved views are shared state: the anonymous guest may not write them.
  const id = crypto.randomUUID();
  const schema = {
    title: "Shared dashboard views", widgets: [],
    variables: [
      { key: "service", title: "Service", type: "values", options: [["api"], ["worker"]] },
      { key: "region", title: "Region", type: "values", options: [["eu"], ["us"]] },
    ],
    tabs: [
      { name: "Overview", variables: ["service"], widgets: [] },
      { name: "Errors", variables: ["service", "region"], widgets: [] },
    ],
  };
  sql(`INSERT INTO projects.dashboards (id,project_id,created_by,title,schema) VALUES ('${id}','${DEMO_PROJECT}','00000000-0000-0000-0000-000000000000','Shared dashboard views','${JSON.stringify(schema)}');`);
  try {
    const root = `/p/${DEMO_PROJECT}/dashboards/${id}`;
    const toolbar = page.locator("#dashboard-views");
    const views = toolbar.getByRole("button", { name: /^Saved views/ });
    await page.goto(`${root}/tab/errors?var-service=worker&var-region=us&since=7D&name=URL+name&name=Another+URL+name`);
    await views.click();
    await toolbar.getByLabel("View name").fill("US worker");
    await toolbar.getByRole("button", { name: "Save view", exact: true }).click();
    await expect(views).toHaveAccessibleName("Saved views: US worker");
    await page.reload();
    await expect(views).toHaveAccessibleName("Saved views: US worker");
    await page.getByRole("tab", { name: "Overview", exact: true }).click();
    await expect(page.locator('#dashboard-variables [name="region"]')).toHaveCount(0);
    await views.click();
    await toolbar.getByRole("link", { name: "Clear filters", exact: true }).click();
    await expect(page).not.toHaveURL(/var-service=/);
    await expect(views).toHaveAccessibleName("Saved views");
    await views.click();
    await toolbar.getByRole("link", { name: "US worker", exact: true }).click();
    await expect(page).toHaveURL(/\/tab\/overview.*var-service=worker/);
    expect(new URL(page.url()).searchParams.get("var-service")).toBe("worker");
    expect(new URL(page.url()).searchParams.get("var-region")).toBe("us");
    expect(new URL(page.url()).searchParams.get("since")).toBe("7D");
    // A variable edited after picking a view marks it as edited, without a page load.
    await expect(views).toHaveAccessibleName("Saved views: US worker");
    await page.evaluate(() => { const u = new URL(location.href); u.searchParams.set("var-service", "api"); history.pushState({}, "", u); window.dispatchEvent(new Event("update-query")); });
    await expect(views).toHaveAccessibleName("Saved views: US worker (edited)");
    await page.getByRole("tab", { name: "Errors", exact: true }).click();
    await expect(page.locator('#dashboard-variables [name="region"]')).toHaveCount(1);
    page.once("dialog", dialog => dialog.accept());
    await views.click();
    await toolbar.getByRole("button", { name: "Delete view US worker", exact: true }).click();
    await expect(toolbar.getByRole("link", { name: "US worker", exact: true })).toHaveCount(0);
  } finally {
    sql(`DELETE FROM projects.dashboards WHERE id='${id}';`);
  }
});

test("overview template scopes filters by tab and shares saved views", async ({ page, baseURL }) => {
  await asDemoAdmin(page, baseURL!); // Saved views are shared state: the anonymous guest may not write them.
  const id = crypto.randomUUID();
  sql(`INSERT INTO projects.dashboards (id,project_id,created_by,title,base_template) VALUES ('${id}','${DEMO_PROJECT}','00000000-0000-0000-0000-000000000000','Overview view adoption','_overview.yaml');`);
  try {
    const root = `/p/${DEMO_PROJECT}/dashboards/${id}`;
    const toolbar = page.locator("#dashboard-views");
    const views = toolbar.getByRole("button", { name: /^Saved views/ });
    await page.goto(`${root}/tab/logs?var-service=api&since=7D`);
    await expect(page.locator('#dashboard-variables input[name="service"]')).toHaveCount(1);
    await expect(page.locator('#dashboard-variables input[name="resource"], #dashboard-variables input[name="database"]')).toHaveCount(0);
    await views.click();
    await toolbar.getByLabel("View name").fill("API logs");
    await toolbar.getByRole("button", { name: "Save view", exact: true }).click();
    await expect(views).toHaveAccessibleName("Saved views: API logs");
    await page.reload();
    await expect(views).toHaveAccessibleName("Saved views: API logs");
    await views.click();
    await toolbar.getByRole("link", { name: "Clear filters", exact: true }).click();
    await expect.poll(() => new URL(page.url()).searchParams.get("var-service")).toBeNull();
    expect(new URL(page.url()).searchParams.get("since")).toBe("7D");
    await page.setViewportSize({ width: 390, height: 844 });
    await page.getByRole("tab", { name: "Infra", exact: true }).click();
    await expect(page.locator('#dashboard-variables input[name="service"], #dashboard-variables input[name="resource"], #dashboard-variables input[name="database"]')).toHaveCount(0);
    await expect(page.locator("#dashboard-variables")).toBeEmpty();
    await page.setViewportSize({ width: 1280, height: 1000 });
    await views.click();
    await toolbar.getByRole("link", { name: "API logs", exact: true }).click();
    await expect(page).toHaveURL(/var-service=api/);
    await page.getByRole("tab", { name: "Service", exact: true }).click();
    await expect(page.locator('#dashboard-variables input[name="service"]')).toHaveCount(1);
    expect(new URL(page.url()).searchParams.get("var-service")).toBe("api");
  } finally {
    sql(`DELETE FROM projects.dashboards WHERE id='${id}';`);
  }
});

// pickerChange_rendersAsReload: widgets waiting on an empty picker asked /widget once it was set,
// which drew them unlike a reload (the waiting card's frame, server-built series) until a refresh.
test("widgets waiting on a picker render as a reload once it is set", async ({ page }) => {
  const id = crypto.randomUUID();
  const query = `resource.service.name == "{{var-app}}"`;
  const schema = {
    title: "Picker reload parity", widgets: [],
    variables: [{ key: "app", title: "Application", type: "values", options: [["frontend"], ["api"]] }],
    tabs: [{ name: "Overview", widgets: [{ type: "group", title: "Experience", layout: { x: 0, y: 0, w: 12, h: 3 }, children: [
      { type: "stat", title: "Sessions", query, layout: { x: 0, y: 0, w: 6, h: 2 } },
      { type: "timeseries_stat", title: "Page views", query, layout: { x: 6, y: 0, w: 6, h: 2 } },
    ] }] }],
  };
  sql(`INSERT INTO projects.dashboards (id,project_id,created_by,title,schema) VALUES ('${id}','${DEMO_PROJECT}','00000000-0000-0000-0000-000000000000','Picker reload parity','${JSON.stringify(schema)}');`);
  try {
    const frames = () => page.locator(".nested-grid [id$='_bordered']").evaluateAll(els => els.map(el => `${el.id} ${el.parentElement?.className}`));
    await page.goto(`/p/${DEMO_PROJECT}/dashboards/${id}/tab/overview?since=1H`);
    await expect(page.getByRole("button", { name: "Choose Application" })).toHaveCount(2);
    await page.evaluate(() => { const u = new URL(location.href); u.searchParams.set("var-app", "frontend"); history.pushState({}, "", u); window.dispatchEvent(new Event("update-query")); });
    await expect(page.getByRole("button", { name: "Choose Application" })).toHaveCount(0);
    await expect(page.locator("#page-views[data-chart-widget]")).toHaveCount(1);
    const picked = await frames();
    await page.reload();
    await expect(page.locator("#page-views[data-chart-widget]")).toHaveCount(1);
    expect(picked).toEqual(await frames());
    // Clearing it asks again rather than charting "".
    await page.evaluate(() => { const u = new URL(location.href); u.searchParams.set("var-app", ""); history.pushState({}, "", u); window.dispatchEvent(new Event("update-query")); });
    await expect(page.getByRole("button", { name: "Choose Application" })).toHaveCount(2);
  } finally {
    sql(`DELETE FROM projects.dashboards WHERE id='${id}';`);
  }
});
