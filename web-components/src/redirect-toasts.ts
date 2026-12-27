// htmx leaves the page for an HX-Redirect before it fires that answer's toast, so the toast was lost
// with the page. Keep it for the page the redirect opens.
const KEY = 'monoscope:redirect-toasts';

document.addEventListener('htmx:after:request', (event) => {
  const { redirect, trigger } = (event as CustomEvent).detail.ctx.hx;
  if (!redirect || !trigger?.startsWith('{') || new URL(redirect, location.href).origin !== location.origin) return;
  const { triggerToast } = JSON.parse(trigger);
  if (triggerToast) sessionStorage.setItem(KEY, JSON.stringify(triggerToast));
});

// The toast listener (BodyWrapper.hs) attaches on this same event, registered before this module runs.
document.addEventListener('DOMContentLoaded', () => {
  const detail = sessionStorage.getItem(KEY);
  sessionStorage.removeItem(KEY);
  if (detail) document.body.dispatchEvent(new CustomEvent('triggerToast', { detail: JSON.parse(detail) }));
});
