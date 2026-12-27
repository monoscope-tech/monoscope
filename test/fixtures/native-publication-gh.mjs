#!/usr/bin/env node
// Local gh fixture: all state stays beside this copied executable.
import assert from 'node:assert/strict';
import { appendFileSync, readFileSync, realpathSync, statSync, writeFileSync } from 'node:fs';
import { basename, dirname, join } from 'node:path';

const root = dirname(realpathSync(process.argv[1])), stateFile = join(root, 'github.json');
const state = JSON.parse(readFileSync(stateFile)), args = process.argv.slice(2), mode = state.mode ?? '';
const value = (flag) => args[args.indexOf(flag) + 1];
const save = () => writeFileSync(stateFile, JSON.stringify(state));
const emit = (value) => console.log(JSON.stringify(value));
assert.equal(process.env.GH_TOKEN, state.token ?? 'ghp_fixture');
assert.equal(process.env.GH_HOST, 'github.com');
assert.ok(process.env.GH_CONFIG_DIR.startsWith(process.cwd()));
assert.ok(!args.join(' ').includes(process.env.GH_TOKEN));
appendFileSync(join(root, 'commands.jsonl'), JSON.stringify(args) + '\n');
if (state.pr && mode === 'fork') state.pr.head.repo.full_name = 'impact-org/fork';
if (state.pr && mode === 'merged') { Object.assign(state.pr, { state: 'closed', merged: true, draft: false }); save(); }
if (args[0] === 'api') {
  const [method, path] = args.slice(args.indexOf('--method') + 1);
  if (path.includes('/git/matching-refs/heads/')) emit(mode === 'merged' ? [] : [[{ ref: 'refs/heads/' + state.branch, object: { sha: state.head } }]]);
  else if (path.includes('/compare/')) emit({ status: mode === 'moved' ? 'diverged' : 'ahead' });
  else if (path.includes('/pulls?')) emit([state.pr ? [state.pr] : []]);
  else if (method === 'POST' && path.endsWith('/labels')) { state.labels = JSON.parse(readFileSync(value('--input'))).labels; save(); emit([]); }
  else if (method === 'PATCH' && path.endsWith('/pulls/7')) {
    state.pr.body = JSON.parse(readFileSync(value('--input'))).body;
    state.writes.push('update'); save(); emit(state.pr);
  } else if (method === 'POST') {
    const body = JSON.parse(readFileSync(value('--input')));
    assert.ok(body.draft === true && body.head === state.branch && body.base === 'main');
    state.pr = { number: 7, html_url: 'https://github.com/impact-org/checkout/pull/7', title: body.title, body: body.body, draft: true, state: 'open', merged: false,
      head: { sha: state.head, ref: state.branch, repo: { full_name: 'impact-org/checkout' } },
      base: { sha: state.base, ref: 'main', repo: { full_name: 'impact-org/checkout' } } };
    (state.writes ??= []).push('create'); save();
    if (mode === 'after-create') process.exit(1);
    emit(state.pr);
  } else if (path.includes('/pulls/')) emit(state.pr);
  else emit({ full_name: 'impact-org/checkout', visibility: mode === 'visibility' ? 'public' : 'private', permissions: { push: mode !== 'denied' } });
} else assert.fail(JSON.stringify(args));
