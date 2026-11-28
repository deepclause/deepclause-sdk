// Same parser/sanitizer as deepclause-web's Markdown, WITHOUT its executable
// HTML fences, dc.call bridge, workspace bridge, or remote media embeds.
import { marked } from '/marked.js';
import DOMPurify from '/purify.js';
let presentFile;
export function configureFileRenderer(renderer){presentFile=renderer;}
marked.setOptions({ gfm: true, breaks: true });
export function markdown(text) {
  const root = document.createElement('div'); root.className = 'markdown';
  root.append(DOMPurify.sanitize(marked.parse(String(text), { async: false }), {
    RETURN_DOM_FRAGMENT: true, SANITIZE_NAMED_PROPS: true,
    ALLOWED_TAGS: ['p', 'br', 'strong', 'b', 'em', 'i', 'del', 's', 'code', 'pre', 'blockquote', 'ul', 'ol', 'li', 'hr', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'a', 'table', 'thead', 'tbody', 'tr', 'th', 'td', 'details', 'summary'],
    ALLOWED_ATTR: ['href', 'title', 'start', 'align'],
    ALLOW_DATA_ATTR: false, ALLOW_ARIA_ATTR: false,
  }));
  for (const link of root.querySelectorAll('a')) {
    const href = link.getAttribute('href') || '';
    // Ordinary relative Markdown links are workspace file references, not executable embeds.
    if (presentFile && href && !/^(?:[a-z][a-z0-9+.-]*:|\/|#)/i.test(href)) {
      try { const path = decodeURIComponent(href); link.replaceWith(presentFile({path},link.textContent)); }
      catch { link.removeAttribute('href'); }
    } else { link.target = '_blank'; link.rel = 'noopener noreferrer'; }
  }
  for (const pre of root.querySelectorAll('pre')) {
    const copy = document.createElement('button'); copy.className = 'btn small code-copy'; copy.type = 'button'; copy.textContent = 'Copy';
    copy.onclick = async () => {
      const value = pre.querySelector('code')?.textContent || pre.textContent;
      try {
        if (navigator.clipboard?.writeText) await navigator.clipboard.writeText(value);
        else throw new Error('Clipboard requires HTTPS or localhost.');
        copy.textContent = 'Copied';
      } catch { copy.textContent = 'Select code to copy'; }
      setTimeout(() => { copy.textContent = 'Copy'; }, 2000);
    };
    pre.append(copy);
  }
  return root;
}
