// EPUB web reader powered by foliate-js (EPUB-only modules, zero mobi/pdf/fb2
// bloat). Strips <script> elements and inline on* event handlers from EPUB
// HTML/XHTML documents before blob URL creation, complementing the strict
// Content-Security-Policy (script-src 'self').

import {
  configure,
  ZipReader,
  BlobReader,
  TextWriter,
  BlobWriter,
} from "foliate-js/vendor/zip.js";
import { EPUB } from "foliate-js/epub.js";
import "foliate-js/paginator.js";
import { SectionProgress, TOCProgress } from "foliate-js/progress.js";
import * as CFI from "foliate-js/epubcfi.js";

let active = null;

function isMarkupPath(name) {
  const lower = (name || "").toLowerCase();
  return (
    lower.endsWith(".xhtml") ||
    lower.endsWith(".html") ||
    lower.endsWith(".htm") ||
    lower.endsWith(".svg")
  );
}

function stripScriptsFromMarkup(text, mime) {
  try {
    const parser = new DOMParser();
    const parseMime =
      mime && mime.includes("xml") ? "application/xhtml+xml" : "text/html";
    let doc = parser.parseFromString(text, parseMime);
    if (doc.querySelector("parsererror")) {
      doc = parser.parseFromString(text, "text/html");
    }
    for (const el of doc.querySelectorAll("script")) {
      el.remove();
    }
    for (const el of doc.querySelectorAll("*")) {
      for (const attr of Array.from(el.attributes)) {
        if (attr.name.toLowerCase().startsWith("on")) {
          el.removeAttribute(attr.name);
        } else if (
          (attr.name === "href" || attr.name === "src") &&
          /^\s*javascript:/i.test(attr.value)
        ) {
          el.removeAttribute(attr.name);
        }
      }
    }
    return parseMime === "application/xhtml+xml" &&
      !doc.querySelector("parsererror")
      ? new XMLSerializer().serializeToString(doc)
      : "<!doctype html>" + doc.documentElement.outerHTML;
  } catch {
    return text.replace(/<script\b[^>]*>[\s\S]*?<\/script>/gi, "");
  }
}

async function makeSafeZipLoader(blob) {
  configure({ useWebWorkers: false });
  const reader = new ZipReader(new BlobReader(blob));
  const entries = await reader.getEntries();
  const map = new Map(entries.map((entry) => [entry.filename, entry]));

  const loadText = async (name) => {
    const entry = map.get(name);
    if (!entry) return null;
    const text = await entry.getData(new TextWriter());
    return isMarkupPath(name) ? stripScriptsFromMarkup(text, "application/xhtml+xml") : text;
  };

  const loadBlob = async (name, type) => {
    const entry = map.get(name);
    if (!entry) return null;
    if (isMarkupPath(name)) {
      const text = await entry.getData(new TextWriter());
      const clean = stripScriptsFromMarkup(text, type || "application/xhtml+xml");
      return new Blob([clean], { type: type || "application/xhtml+xml" });
    }
    return entry.getData(new BlobWriter(type));
  };

  const getSize = (name) => map.get(name)?.uncompressedSize ?? 0;
  return { entries, loadText, loadBlob, getSize };
}

function flattenToc(items, depth = 0, out = []) {
  for (const item of items || []) {
    if (item.label && item.href) {
      out.push({ label: String(item.label).trim(), href: String(item.href), depth });
    }
    if (item.subitems && item.subitems.length > 0) {
      flattenToc(item.subitems, depth + 1, out);
    }
  }
  return out;
}

function buildReaderCss(fontSize) {
  const isDark =
    window.matchMedia &&
    window.matchMedia("(prefers-color-scheme: dark)").matches;
  const bg = isDark ? "#121316" : "#fdfcff";
  const fg = isDark ? "#e3e2e6" : "#1a1c1e";
  const link = isDark ? "#a8c7fa" : "#1a73e8";
  return `
    @namespace epub "http://www.idpf.org/2007/ops";
    html {
      color-scheme: ${isDark ? "dark" : "light"};
      background: ${bg} !important;
      color: ${fg} !important;
      font-size: ${fontSize}px !important;
    }
    body {
      background: transparent !important;
      color: ${fg} !important;
      line-height: 1.65 !important;
      font-family: Georgia, "Times New Roman", serif;
    }
    a, a:link { color: ${link} !important; }
    img, svg { max-width: 100%; height: auto; }
  `;
}

export function unmount_reader() {
  if (!active) return;
  active.cancelled = true;
  if (active.onKey) window.removeEventListener("keydown", active.onKey);
  try {
    active.paginator?.destroy?.();
  } catch {}
  try {
    active.book?.destroy?.();
  } catch {}
  if (active.container) active.container.replaceChildren();
  active = null;
}

export function mount_reader(
  containerId,
  fileUrl,
  initialCfi,
  fontSize,
  flow,
  onReady,
  onRelocate,
  onError
) {
  unmount_reader();
  const state = {
    cancelled: false,
    container: null,
    book: null,
    paginator: null,
    sectionProgress: null,
    tocProgress: null,
    fontSize: fontSize || 18,
    onKey: null,
  };
  active = state;

  const start = async () => {
    // Wait one animation frame so Lustre has painted the container div.
    await new Promise((r) => requestAnimationFrame(r));
    if (state.cancelled) return;
    const container = document.getElementById(containerId);
    if (!container) {
      onError("Reader container not found.");
      return;
    }
    state.container = container;
    container.replaceChildren();

    const res = await fetch(fileUrl, { credentials: "same-origin" });
    if (!res.ok) {
      onError(`Could not load EPUB (HTTP ${res.status}).`);
      return;
    }
    const blob = await res.blob();
    if (state.cancelled) return;

    const loader = await makeSafeZipLoader(blob);
    const book = await new EPUB(loader).init();
    if (state.cancelled) {
      book.destroy?.();
      return;
    }
    state.book = book;

    const ids = book.sections.map((s) => s.id);
    state.sectionProgress = new SectionProgress(book.sections, 1500, 1600);
    state.tocProgress = new TOCProgress();
    await state.tocProgress.init({
      toc: book.toc ?? [],
      ids,
      splitHref: book.splitTOCHref.bind(book),
      getFragment: book.getTOCFragment.bind(book),
    });

    const paginator = document.createElement("foliate-paginator");
    paginator.style.display = "block";
    paginator.style.width = "100%";
    paginator.style.height = "100%";
    paginator.setAttribute("flow", flow === "scrolled" ? "scrolled" : "paginated");
    paginator.setAttribute("gap", "5%");
    paginator.setAttribute("max-inline-size", "720px");
    state.paginator = paginator;

    const handleKey = (e) => {
      if (e.target && (e.target.tagName === "INPUT" || e.target.tagName === "TEXTAREA")) {
        return;
      }
      if (e.key === "ArrowLeft" || e.key === "PageUp") {
        e.preventDefault();
        paginator.prev();
      } else if (e.key === "ArrowRight" || e.key === "PageDown" || e.key === " ") {
        e.preventDefault();
        paginator.next();
      }
    };
    state.onKey = handleKey;
    window.addEventListener("keydown", handleKey);

    paginator.addEventListener("load", (e) => {
      const { doc } = e.detail;
      if (doc) {
        doc.addEventListener("keydown", handleKey);
      }
    });

    paginator.addEventListener("relocate", (e) => {
      const { index, fraction, range } = e.detail;
      const progress = state.sectionProgress?.getProgress(index, fraction) ?? {
        fraction: 0,
      };
      const tocItem = state.tocProgress?.getProgress(index, range);
      let cfi = "";
      try {
        const base = book.sections[index]?.cfi;
        cfi = base && range ? CFI.joinIndir(base, CFI.fromRange(range)) : base || "";
      } catch {
        cfi = book.sections[index]?.cfi || "";
      }
      onRelocate(
        cfi,
        typeof progress.fraction === "number" ? progress.fraction : 0,
        tocItem?.label ? String(tocItem.label).trim() : ""
      );
    });

    container.append(paginator);
    paginator.setStyles?.(buildReaderCss(state.fontSize));
    paginator.open(book);

    const toc = flattenToc(book.toc);
    onReady(JSON.stringify(toc));

    if (initialCfi) {
      try {
        const resolved = book.resolveCFI(initialCfi);
        if (resolved) {
          await paginator.goTo(resolved);
          return;
        }
      } catch {}
    }
    await paginator.goTo({ index: 0 });
  };

  start().catch((err) => {
    if (!state.cancelled) {
      onError(err?.message || "Failed to open EPUB.");
    }
  });
}

export function reader_prev() {
  active?.paginator?.prev?.();
}

export function reader_next() {
  active?.paginator?.next?.();
}

export function reader_go_to_href(href) {
  if (!active?.book || !active?.paginator) return;
  try {
    const resolved = active.book.resolveHref(href);
    if (resolved) active.paginator.goTo(resolved);
  } catch {}
}

export function reader_set_font_size(px) {
  if (!active?.paginator) return;
  active.fontSize = px;
  active.paginator.setStyles?.(buildReaderCss(px));
}

export function reader_set_flow(flow) {
  if (!active?.paginator) return;
  active.paginator.setAttribute("flow", flow === "scrolled" ? "scrolled" : "paginated");
}
