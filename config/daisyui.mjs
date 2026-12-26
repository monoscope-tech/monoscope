import daisyui from 'daisyui';

// DaisyUI's `:has(…) ::placeholder` and `:has(…) > :nth-child()` rules make Chrome restyle everything
// under each `group/pg` wrapper on any DOM change (2,200 elements for one row count), so form
// controls lose them here; tailwind.css has the `:has()`-free equivalents.
const COSTLY = /::placeholder|^> :nth-child/;
const withoutCostly = (css, inHas = false) =>
  Array.isArray(css) ? css.map((c) => withoutCostly(c, inHas))
  : typeof css !== 'object' ? css
  : Object.fromEntries(Object.entries(css).filter(([key]) => !(inHas && COSTLY.test(key)))
      .map(([key, value]) => [key, withoutCostly(value, inHas || key.includes(':has('))]));
const isControl = (selector) => /^\.(toggle|input|select|textarea|file-input)$/.test(selector);
const controls = (css) => Object.fromEntries(Object.entries(css).map(([key, value]) => [key, isControl(key) ? withoutCostly(value) : value]));

const plugin = (options) => {
  const { handler, ...rest } = daisyui(options);
  return { ...rest, handler: (api) => handler({ ...api, addComponents: (css) => api.addComponents(controls(css)) }) };
};
plugin.__isOptionsFunction = true;
export default plugin;
