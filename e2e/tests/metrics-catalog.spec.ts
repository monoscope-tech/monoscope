import { test, expect } from '@playwright/test';
import { DEMO_PROJECT, sql, tfSql } from './helpers';

const url = `/p/${DEMO_PROJECT}/metrics`;
const cleanup = `DELETE FROM otel_metrics WHERE project_id='${DEMO_PROJECT}' AND metric_name LIKE 'uxcatalog%';
DELETE FROM otel_metrics_meta WHERE project_id='${DEMO_PROJECT}' AND metric_name LIKE 'uxcatalog%';`;

test.describe('metrics catalog', () => {
  test.describe.configure({ mode: 'default' });
  test.beforeAll(() => {
    sql(cleanup + `
      INSERT INTO otel_metrics_meta (project_id,metric_name,metric_type,metric_unit,metric_description,
        service_name,scope_name,metric_labels,first_seen_at,last_seen_at,first_timestamp,last_timestamp)
      SELECT '${DEMO_PROJECT}', 'uxcatalog' || family || '.metric.' || lpad(n::text,2,'0'),
        'GAUGE','1','Catalog browser fixture', 'ux-checkout','e2e',ARRAY['attributes.region'],now(),now(),now(),now()
      FROM unnest(ARRAY['db','runtime']) family CROSS JOIN generate_series(1,24) n;
      INSERT INTO otel_metrics (project_id,id,series_id,timestamp,metric_name,metric_type,metric_unit,value,resource,resource___service___name)
      SELECT '${DEMO_PROJECT}', gen_random_uuid(), metric_name, now() - n * interval '1 minute',
        metric_name,'GAUGE','1',n,'{"service":{"name":"ux-checkout"}}'::jsonb,'ux-checkout'
      FROM otel_metrics_meta CROSS JOIN generate_series(1,20) n
      WHERE project_id='${DEMO_PROJECT}' AND metric_name LIKE 'uxcatalog%';`);
  });
  // Charts read the points from TimeFusion (one statement per table: TF deletes nothing for an IN list).
  const tfCleanup = `DELETE FROM otel_metrics WHERE project_id = '${DEMO_PROJECT}' AND metric_name LIKE 'uxcatalog%'`;
  test.beforeAll(() => {
    tfSql(tfCleanup);
    tfSql(`INSERT INTO otel_metrics (project_id, id, series_id, timestamp, date, ingested_at, metric_name, metric_type, metric_unit,
        flags, dropped_attributes_count, message_size_bytes, value, resource, resource___service___name)
      SELECT '${DEMO_PROJECT}' AS p, concat(mn, '-', n) AS i, mn AS s,
        to_timestamp_micros(CAST(extract(epoch from now()) * 1000000 AS BIGINT) - n * 60000000) AS t, CAST(now() AS DATE) AS d, now() AS ia,
        mn, 'GAUGE' AS mt, '1' AS mu, 0 AS f, 0 AS dac, 0 AS msb, CAST(n AS DOUBLE) AS v, '{"service":{"name":"ux-checkout"}}' AS r, 'ux-checkout' AS sv
      FROM (SELECT concat('uxcatalog', CASE WHEN fam = 1 THEN 'db' ELSE 'runtime' END, '.metric.', lpad(CAST(k AS VARCHAR), 2, '0')) AS mn
            FROM generate_series(1, 2) AS f(fam) CROSS JOIN generate_series(1, 24) AS g(k)) AS names
      CROSS JOIN generate_series(1, 20) AS b(n)`);
  });
  test.afterAll(() => { sql(cleanup); tfSql(tfCleanup); });

  test('search filters every page and survives view changes and reload', async ({ page }) => {
    await page.goto(url + '?q=uxcatalog&since=6H');
    await page.getByRole('searchbox', { name: 'Search metrics', exact: true }).fill('uxcatalogruntime');
    await page.locator('#metric-filters').getByRole('button', { name: 'Search', exact: true }).click();
    await expect(page).toHaveURL(/q=uxcatalogruntime/);
    await expect(page.locator('#metrics-toolbar')).toContainText('24 matching metrics');
    // The next page may already be swapping in: scroll the container, not a sentinel it replaces.
    await page.locator('#main-content').evaluate(el => el.scrollTo(0, el.scrollHeight));
    await expect(page.locator('.metric_filterble')).toHaveCount(24);
    expect(await page.locator('.metric_filterble').evaluateAll(cards => cards.every(c => c.id.includes('uxcatalogruntime')))).toBe(true);
    await expect(page.getByText('All matching metrics loaded.')).toBeVisible();
    // History restoration can go back to the server; under load that outlived the default 5s, both ways.
    await page.goBack();
    await expect(page).toHaveURL(/q=uxcatalog(&|$)/);
    await expect(page.locator('#search-input')).toHaveValue('uxcatalog', { timeout: 15_000 });
    await page.goForward();
    await expect(page).toHaveURL(/q=uxcatalogruntime/);
    await expect(page.locator('#search-input')).toHaveValue('uxcatalogruntime', { timeout: 15_000 });
    await page.getByRole('tab', { name: 'Table', exact: true }).click();
    await expect(page).toHaveURL(/q=uxcatalogruntime/);
    expect(new URL(page.url()).searchParams.get('since')).toBe('6H');
    await expect(page.locator('#search-input')).toHaveValue('uxcatalogruntime');
    await page.reload();
    await expect(page.locator('#search-input')).toHaveValue('uxcatalogruntime');
    await page.getByRole('tab', { name: 'Charts', exact: true }).click();
    await expect(page.locator('#metrics-toolbar')).toContainText('24 matching metrics');
  });

  test('scroll loads ahead, preserves position, and keeps filters visible', async ({ page }) => {
    await page.setViewportSize({ width: 1280, height: 720 });
    // Hold the actual server response to verify the loading and fallback controls. The next page
    // loads a screen ahead of the end, which on a short page is straight after the first.
    let release!: () => void;
    const gate = new Promise<void>(resolve => { release = resolve; });
    await page.route('**/metrics?**append=true', async route => { await gate; await route.continue(); });
    await page.goto(url + '?q=uxcatalog');
    await expect(page.locator('.metric_filterble')).toHaveCount(12);
    await page.locator('#main-content').evaluate(el => { el.scrollTop = 420; });
    await expect(page.locator('#metric-pagination')).toHaveClass(/htmx-request/);
    const before = await page.locator('#main-content').evaluate(el => el.scrollTop);
    await expect(page.locator('#metrics-toolbar')).toBeInViewport();
    release();
    await expect(page.locator('.metric_filterble')).toHaveCount(24);
    const after = await page.locator('#main-content').evaluate(el => el.scrollTop);
    expect(Math.abs(after - before)).toBeLessThan(5);
    await expect(page.locator('#metrics-toolbar')).toBeInViewport();
  });

  test('service choices work by keyboard and groups include later catalog pages', async ({ page }) => {
    await page.goto(url + '?q=uxcatalog');
    await expect(page.getByRole('combobox', { name: 'Filter by metric group' }).locator('option[value="uxcatalogruntime."]')).toHaveCount(1);
    const servicePicker = page.getByRole('button', { name: 'Filter by service', exact: true });
    await servicePicker.focus();
    await page.keyboard.press('Enter');
    const searchbox = page.getByRole('searchbox', { name: 'Search services', exact: true });
    await expect(page.getByRole('option', { name: 'ux-checkout', exact: true })).toBeVisible();
    let release!: () => void;
    const gate = new Promise<void>(resolve => { release = resolve; });
    await page.route('**/metrics/services?**', async route => {
      const response = await route.fetch();
      await gate;
      await route.fulfill({ response });
    });
    await searchbox.fill('ux-checkout');
    await expect(searchbox).toHaveClass(/htmx-request/);
    while (!(await page.locator('#metric-service-options [role="option"].active').textContent())?.includes('ux-checkout')) {
      await searchbox.press('ArrowDown');
    }
    await searchbox.press('Enter');
    release();
    await expect(page).toHaveURL(/metric_source=ux-checkout/);
    await expect(servicePicker).toContainText('ux-checkout');
    await expect.poll(() => page.evaluate(() => {
      const el = document.querySelector('[data-chart-widget]');
      return (window as any).echarts?.getInstanceByDom(el)?.getOption()?.dataset?.[0]?.source?.length ?? 0;
    }), { timeout: 20000 }).toBeGreaterThan(1);
    const firstCard = page.locator('.metric_filterble').first();
    await firstCard.getByRole('button', { name: /^Group by/ }).click();
    await firstCard.getByRole('button', { name: 'attributes.region', exact: true }).click();
    await expect(firstCard).toContainText('attributes.region');
    await expect.poll(() => page.evaluate(() => {
      const el = document.querySelector('[data-chart-widget]');
      return (window as any).echarts?.getInstanceByDom(el)?.getOption()?.dataset?.[0]?.source?.length ?? 0;
    }), { timeout: 20000 }).toBeGreaterThan(1);
  });

  test('empty search offers recovery and preserves literal special characters', async ({ page }) => {
    await page.goto(url + '?q=uxcatalog');
    await page.locator('#search-input').fill('missing%_&+');
    await page.locator('#metric-filters').getByRole('button', { name: 'Search', exact: true }).click();
    await expect(page.getByText('No metrics match these filters')).toBeVisible();
    expect(new URL(page.url()).searchParams.get('q')).toBe('missing%_&+');
    await expect(page.locator('.metric_filterble')).toHaveCount(0);
    await page.getByRole('link', { name: 'Clear filters', exact: true }).first().click();
    await expect(page.locator('#search-input')).toHaveValue('');
  });

  test('failed automatic pagination has a working manual retry', async ({ page }) => {
    await page.route('**/metrics?**append=true', route => route.fulfill({ status: 503, body: 'Temporarily unavailable' }), { times: 1 });
    const failed = page.waitForResponse(r => r.url().includes('append=true') && r.status() === 503);
    await page.goto(url + '?q=uxcatalog');
    await page.locator('#metric-pagination').scrollIntoViewIfNeeded();
    await failed;
    const more = page.getByRole('link', { name: 'Load more metrics' });
    await expect(more).toBeVisible();
    await more.click();
    await expect(page.locator('.metric_filterble')).toHaveCount(24);
  });

  test('charts render real data without misleading total badges', async ({ page }) => {
    await page.goto(url + '?q=uxcatalogruntime.metric.01');
    await expect.poll(() => page.evaluate(() => {
      const el = document.querySelector('[data-chart-widget]');
      const chart = (window as any).echarts?.getInstanceByDom(el);
      return chart?.getOption()?.dataset?.[0]?.source?.length ?? 0;
    }), { timeout: 20000 }).toBeGreaterThan(1);
    await expect(page.locator('.metric_filterble [id$="Value"]:visible')).toHaveCount(0);
    await expect(page.locator('.metric_filterble')).toContainText('All values');
  });

  test('dragging across a chart zooms the page, a click does not, and a finger can still scroll', async ({ page, browser }) => {
    const query = '?q=uxcatalogruntime.metric.01&since=1H';
    const drawn = (p: typeof page) => expect.poll(() => p.evaluate(() => {
      const el = document.querySelector('[data-chart-widget]');
      return (window as any).echarts?.getInstanceByDom(el)?.getOption()?.dataset?.[0]?.source?.length ?? 0;
    }), { timeout: 20000 }).toBeGreaterThan(1);
    const chart = page.locator('[data-chart-widget]').first();
    const range = () => { const q = new URL(page.url()).searchParams; return [q.get('from'), q.get('to')].map(t => Date.parse(t || '')); };
    // Twice: the first zoom redraws the chart under the mouse, which must stay ready for the next.
    const drag = async (from: number, to: number) => {
      const box = (await chart.boundingBox())!;
      await page.mouse.move(box.x + box.width * from, box.y + box.height / 2);
      await page.mouse.down();
      await page.mouse.move(box.x + box.width * to, box.y + box.height / 2, { steps: 8 });
      await page.mouse.up();
    };
    await page.goto(url + query);
    await drawn(page);
    await chart.click();
    await page.waitForTimeout(300);
    expect(new URL(page.url()).searchParams.get('since')).toBe('1H');
    await drag(0.5, 0.9);
    await expect.poll(() => range()[1] - range()[0]).toBeGreaterThan(10 * 60_000);
    const first = range();
    expect(first[1] - first[0]).toBeLessThan(45 * 60_000);
    await expect(page.locator('[id$="-currentRange"]').first()).not.toContainText('Last');
    await expect(chart).toHaveAttribute('aria-busy', 'false');
    await drag(0.6, 0.8);
    await expect.poll(() => range()[1] - range()[0]).toBeLessThan((first[1] - first[0]) / 2);

    const touch = await browser.newContext({ hasTouch: true, isMobile: true, viewport: { width: 390, height: 800 } });
    const phone = await touch.newPage();
    await phone.goto(url + query);
    await drawn(phone);
    const box = (await phone.locator('[data-chart-widget]').first().boundingBox())!;
    const cdp = await touch.newCDPSession(phone);
    const at = (x: number) => [{ x: box.x + box.width * x, y: box.y + box.height / 2 }];
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: at(0.3) });
    for (const x of [0.4, 0.5, 0.6, 0.7]) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: at(x) });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await phone.waitForTimeout(500);
    expect(new URL(phone.url()).searchParams.get('since')).toBe('1H');
    await touch.close();
  });

  test('a new search cancels an older scroll request', async ({ page }) => {
    await page.setViewportSize({ width: 1280, height: 720 });
    let release!: () => void;
    const gate = new Promise<void>(resolve => { release = resolve; });
    await page.route('**/metrics?**append=true', async route => { await gate; await route.continue().catch(() => {}); });
    const pending = page.waitForRequest(r => r.url().includes('append=true'));
    await page.goto(url + '?q=uxcatalog');
    await page.locator('#main-content').evaluate(el => { el.scrollTop = 420; });
    await pending;
    await page.locator('#search-input').fill('uxcatalogruntime.metric.01');
    await page.locator('#metric-filters').getByRole('button', { name: 'Search', exact: true }).click();
    await expect(page.locator('.metric_filterble')).toHaveCount(1);
    release();
    await expect(page.locator('.metric_filterble')).toHaveCount(1);
    await expect(page.locator('.metric_filterble')).toHaveAttribute('id', /uxcatalogruntime_metric_01$/);
  });

  test('mobile toolbar fits and remains usable in both themes', async ({ page }) => {
    await page.setViewportSize({ width: 390, height: 844 });
    for (const colorScheme of ['light', 'dark'] as const) {
      // The dashboard defaults to dark and only honours an explicit theme cookie;
      // the OS colour scheme deliberately does not drive it.
      await page.context().addCookies([{ name: 'theme', value: colorScheme, url: test.info().project.use.baseURL as string }]);
      await page.goto(url + '?q=uxcatalog');
      await expect(page.locator('body')).toHaveAttribute('data-theme', colorScheme);
      expect(await page.evaluate(() => document.body.scrollWidth)).toBeLessThanOrEqual(390);
      await page.locator('#main-content').evaluate(el => { el.scrollTop = 500; });
      await expect(page.locator('#search-input')).toBeInViewport();
      await expect(page.locator('#metric-filters').getByRole('button', { name: 'Search', exact: true })).toBeInViewport();
    }
  });

  test('search and pagination work without JavaScript', async ({ browser }) => {
    const context = await browser.newContext({ javaScriptEnabled: false });
    const page = await context.newPage();
    await page.goto((test.info().project.use.baseURL as string) + url + '?q=uxcatalog');
    await page.locator('#search-input').fill('uxcatalogruntime');
    await page.locator('#metric-filters').getByRole('button', { name: 'Search', exact: true }).click();
    await expect(page.locator('.metric_filterble')).toHaveCount(12);
    await page.getByRole('link', { name: 'Load more metrics' }).click();
    await expect(page.locator('#main-content')).toBeVisible();
    await expect(page.locator('.metric_filterble')).toHaveCount(12);
    await expect(page.locator('.metric_filterble').first()).toHaveAttribute('id', /13$/);
    await context.close();
  });
});
