// Geometry reused from deepclause-web/src/components/icons.tsx.
const paths = {
  file: ['M14 2H6v20h12V6z','M14 2v5h5M9 12h6M9 16h6'],
  folder: ['M3 5h7l2 3h9v12H3z'],
  download: ['M12 3v12m-5-5 5 5 5-5M5 16v5h14v-5'],
  clock: ['M12 2a10 10 0 1 0 0 20 10 10 0 0 0 0-20Z','M12 6v6l4 2'],
  send: ['M22 2 11 13', 'M22 2 15 22l-4-9-9-4Z'],
  stop: ['M6 6h12v12H6z'], plus: ['M12 5v14M5 12h14'],
  play: ['M6 4l14 8-14 8z'], close: ['M6 6l12 12M18 6 6 18'],
  menu: ['M4 6h16M4 12h16M4 18h16'],
  processes: ['m12 2 9 5-9 5-9-5 9-5Z', 'm3 12 9 5 9-5', 'm3 17 9 5 9-5'],
  terminal: ['m4 17 6-5-6-5M12 19h8'],
  edit: ['m16 3 5 5-12 12-6 1 1-6L16 3Z', 'm13 6 5 5'],
  trash: ['M3 6h18M8 6V4h8v2M6 6l1 14h10l1-14'],
  chat: ['M21 11.5a8.4 8.4 0 0 1-.9 3.8 8.5 8.5 0 0 1-7.6 4.7 8.4 8.4 0 0 1-3.8-.9L3 21l1.9-5.7a8.4 8.4 0 0 1-.9-3.8 8.5 8.5 0 0 1 4.7-7.6 8.4 8.4 0 0 1 3.8-.9h.5a8.5 8.5 0 0 1 8 8v.5Z'],
  diagram: ['M12 3v5M5 16v-5h14v5', 'M9 2h6v5H9zM2 16h6v6H2zM16 16h6v6h-6z'],
  trace: ['M4 4h6M4 12h6M4 20h6M14 4h6M14 12h6M14 20h6M7 4v16M17 4v16'],
  details: ['M4 6h16M4 12h16M4 18h16'],
  info: ['M12 2a10 10 0 1 0 0 20 10 10 0 0 0 0-20Z', 'M12 11v6M12 7h.01'],
  tools: ['m14.7 6.3 3 3-9.4 9.4a2.1 2.1 0 0 1-3-3l9.4-9.4Z', 'M14 3a6 6 0 0 0-4 7l4 4a6 6 0 0 0 7-4l-4 1-4-4 1-4Z'],
};
export function icon(name) {
  const svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
  for (const [key, value] of Object.entries({ viewBox: '0 0 24 24', width: '16', height: '16', fill: 'none', stroke: 'currentColor', 'stroke-width': '1.7', 'stroke-linecap': 'round', 'stroke-linejoin': 'round', 'aria-hidden': 'true' })) svg.setAttribute(key, value);
  for (const d of paths[name] || paths.tools) { const path = document.createElementNS(svg.namespaceURI, 'path'); path.setAttribute('d', d); svg.append(path); }
  return svg;
}
export function decorate(root = document) {
  for (const node of root.querySelectorAll('[data-icon]')) { node.prepend(icon(node.dataset.icon)); delete node.dataset.icon; }
}
