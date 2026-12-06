import { describe, expect, test } from 'vitest';
import { analysisFilters, flowPathFrom, nextFlowsQuery } from '../src/analytics';

const flows = [
  ['depth', 'source', 'target', 'persons'],
  ['1', '/', '/pricing', '105'],
  ['1', '/', '$exit', '26'],
  ['2', '/pricing', '/', '99'],
  ['2', '/pricing', '/signup', '57'],
  ['2', '/pricing', '/docs', '20'],
  ['3', '/signup', '$exit', '40'],
  ['3', '/signup', '/api/signup', '17'],
  ['3', '/docs', '/', '9'],
];

describe('flowPathFrom', () => {
  test('follows the busiest next page from a node, skipping exits and pages already on the path', () => {
    expect(flowPathFrom(flows, 0, '/')).toEqual(['/', '/pricing', '/signup']);
    expect(flowPathFrom(flows, 2, '/signup')).toEqual(['/signup', '/api/signup']);
  });
  test('starts from any column', () => {
    expect(flowPathFrom(flows, 2, '/docs')).toEqual(['/docs', '/']);
  });
});

describe('analysisFilters', () => {
  test('a query that is only an analysis has no filters', () => {
    expect(analysisFilters('funnel by attributes.user.id steps (name == "a")')).toBe('');
    expect(analysisFilters('kind == "server" | funnel steps (name == "a")')).toBe('kind == "server"');
  });
});

describe('nextFlowsQuery', () => {
  test('flows from a funnel step, by the same person and over the field the step names', () => {
    expect(
      nextFlowsQuery(
        'funnel by attributes.user.id within 1d steps (attributes.url.path == "/", attributes.url.path == "/pricing")',
        'attributes.url.path == "/pricing"'
      )
    ).toBe('paths by attributes.user.id node attributes.url.path from (attributes.url.path == "/pricing") depth 3');
    expect(nextFlowsQuery('kind == "server" | funnel steps (name == "GET /a")', 'name == "GET /a"')).toBe(
      'kind == "server" | paths node name from (name == "GET /a") depth 3'
    );
  });
});
