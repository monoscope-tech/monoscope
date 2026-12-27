import { test, expect } from '@playwright/test';
import { DEMO_PROJECT, asDemoAdmin, sql } from './helpers';

const llm = (view: string) => `/p/${DEMO_PROJECT}/llm?view=${view}`;

test('an eval example fills the form, and gives back what it replaced', async ({ page }) => {
  await page.goto(llm('evals'));
  const form = page.locator('form').filter({ has: page.locator('#eval-name') });
  await form.waitFor({ state: 'attached' });
  if (!(await form.isVisible())) await page.getByText('New eval', { exact: true }).click();
  const [name, about] = [page.locator('#eval-name'), page.locator('#eval-description')];
  const undo = form.getByRole('button', { name: 'Undo' });

  // The hint follows the switch: under "Is not true" it named a problem, which flags the opposite.
  await expect(about).toHaveAttribute('placeholder', /repeats a request/);
  await form.getByText('Is not true').click();
  await expect(about).toHaveAttribute('placeholder', /had its answer/);

  // One example over another is not a loss; over typed text it is.
  await form.getByRole('button', { name: /^Asks for a human/ }).click();
  await expect(form.getByRole('radio', { name: 'Happens' })).toBeChecked();
  await form.getByRole('button', { name: /^Courteous/ }).click();
  await expect(name).toHaveValue('Courteous');
  await expect(undo).toBeHidden();
  await about.fill('Every reply is kind.');
  await form.getByRole('button', { name: /^User frustration/ }).click();
  await expect(name).toHaveValue('User frustration');
  await undo.click();
  await expect(name).toHaveValue('Courteous');
  await expect(about).toHaveValue('Every reply is kind.');
  await expect(form.getByRole('radio', { name: 'Is not true' })).toBeChecked();
  await expect(undo).toBeHidden();
});

test('a demo visitor who tries or creates an eval is offered sign-up, and keeps what they typed', async ({ page }) => {
  await page.goto(llm('evals'));
  const about = page.locator('#eval-description');
  await about.waitFor({ state: 'attached' });
  if (!(await about.isVisible())) await page.getByText('New eval', { exact: true }).click();
  await page.locator('#eval-name').fill('Polite');
  await about.fill('Every reply is kind.');
  const offers = page.locator('#toastsParent').getByText('Sign up to do this');
  await page.getByRole('button', { name: /^Try on/ }).click();
  await expect(offers).toHaveCount(1);
  await page.getByRole('button', { name: 'Create eval' }).click();
  await expect(offers).toHaveCount(2);
  await expect(page.locator('#toastsParent a[href="/login?screen_hint=signup"]').first()).toBeVisible();
  await expect(about).toHaveValue('Every reply is kind.');
});

test('a ready-made eval is added with one click', async ({ page, baseURL }) => {
  test.skip(!process.env.E2E_BASE_URL, 'Requires a disposable fixture database');
  await asDemoAdmin(page, baseURL!);
  const wipe = () => sql(`DELETE FROM apis.llm_signals WHERE project_id='${DEMO_PROJECT}' AND name='Answer is correct'`);
  wipe();
  try {
    await page.goto(llm('evals'));
    const add = page.getByRole('button', { name: 'Add Answer is correct' });
    await add.click();
    await expect(page.getByRole('button', { name: 'Edit Answer is correct' })).toBeVisible();
    await expect(add).toBeHidden();
  } finally { wipe(); }
});

test('a starter prompt fills its name and template', async ({ page }) => {
  await page.goto(llm('prompts'));
  await page.locator('#prompt-name').waitFor({ state: 'attached' });
  if (!(await page.locator('#prompt-name').isVisible())) await page.getByText('New prompt', { exact: true }).click();
  await page.getByRole('button', { name: /^Sort into categories/ }).click();
  await expect(page.locator('#prompt-name')).toHaveValue('message-category');
  await expect(page.locator('#prompt-template')).toHaveValue(/\{\{categories\}\}/);
});

test('a page refresh leaves an open eval edit alone', async ({ page, baseURL }) => {
  test.skip(!process.env.E2E_BASE_URL, 'Requires a disposable fixture database');
  await asDemoAdmin(page, baseURL!);
  const name = `Edited ${Date.now()}`;
  sql(`INSERT INTO apis.llm_signals (project_id,kind,name,description) VALUES ('${DEMO_PROJECT}','judge','${name}','It was solved.')`);
  try {
    await page.goto(llm('evals'));
    await page.getByRole('button', { name: `Edit ${name}` }).click();
    const dialog = page.getByRole('dialog', { name: `Edit ${name}` });
    await dialog.getByRole('textbox').fill('The problem was solved.');
    const refreshed = page.waitForResponse((r) => r.url().includes('deferred=1'));
    await page.evaluate(() => document.body.dispatchEvent(new CustomEvent('update-query', { bubbles: true })));
    await refreshed;
    await page.waitForTimeout(500); // the swap itself; there is nothing to see when it goes right
    await expect(dialog).toBeVisible();
    await expect(dialog.getByRole('textbox')).toHaveValue('The problem was solved.');
  } finally { sql(`DELETE FROM apis.llm_signals WHERE name='${name}'`); }
});
