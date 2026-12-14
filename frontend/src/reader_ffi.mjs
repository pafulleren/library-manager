// EPUB web reader powered by foliate-js (EPUB-only modules, zero mobi/pdf/fb2
// bloat).
//
// - Strips <script> elements, on* handlers, and javascript: URLs from EPUB
//   markup before blob URL creation, complementing the strict CSP.
// - Uses HTTP Range requests (lazy loading) for EPUBs > 2 MB so large books
//   open immediately over remote connections.
// - Provides a pure-JS SHA-1 fallback for IDPF font deobfuscation when
//   accessed over plain HTTP (where crypto.subtle is unavailable).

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

const RANGE_THRESHOLD_BYTES = 2 * 1024 * 1024;
let active = null;

// Pure-JS SHA-1 fallback for non-secure contexts (plain HTTP on LAN/remote).
function sha1Sync(bytes) {
  const len = bytes.length;
  const bitLen = len * 8;
  const paddedLen = (((len + 9 + 63) >> 6) << 6);
  const msg = new Uint8Array(paddedLen);
  msg.set(bytes);
  msg[len] = 0x80;
  const view = new DataView(msg.buffer);
  view.setUint32(paddedLen - 8, Math.floor(bitLen / 0x100000000), false);
  view.setUint32(paddedLen - 4, bitLen >>> 0, false);

  let h0 = 0x67452301;
  let h1 = 0xefcdab89;
  let h2 = 0x98badcfe;
  let h3 = 0x10325476;
  let h4 = 0xc3d2e1f0;
  const w = new Int32Array(80);
  const rotl = (n, s) => (n << s) | (n >>> (32 - s));

  for (let off = 0; off < paddedLen; off += 64) {
    for (let i = 0; i < 16; i++) w[i] = view.getInt32(off + i * 4, false);
    for (let i = 16; i < 80; i++) {
      w[i] = rotl(w[i - 3] ^ w[i - 8] ^ w[i - 14] ^ w[i - 16], 1);
    }
    let a = h0, b = h1, c = h2, d = h3, e = h4;
    for (let i = 0; i < 80; i++) {
      let f, k;
      if (i < 20) { f = (b & c) | (~b & d); k = 0x5a827999; }
      else if (i < 40) { f = b ^ c ^ d; k = 0x6ed9eba1; }
      else if (i < 60) { f = (b & c) | (b & d) | (c & d); k = 0x8f1bbcdc; }
      else { f = b ^ c ^ d; k = 0xca62c1d6; }
      const temp = (rotl(a, 5) + f + e + k + w[i]) | 0;
      e = d; d = c; c = rotl(b, 30); b = a; a = temp;
    }
    h0 = (h0 + a) | 0;
    h1 = (h1 + b) | 0;
    h2 = (h2 + c) | 0;
    h3 = (h3 + d) | 0;
    h4 = (h4 + e) | 0;
  }

  const out = new Uint8Array(20);
  const outView = new DataView(out.buffer);
  outView.setUint32(0, h0 >>> 0, false);
  outView.setUint32(4, h1 >>> 0, false);
  outView.setUint32(8, h2 >>> 0, false);
  outView.setUint32(12, h3 >>> 0, false);
  outView.setUint32(16, h4 >>> 0, false);
  return out;
}

async function safeSha1(str) {
  const data = new TextEncoder().encode(str);
  if (globalThis.crypto?.subtle?.digest) {
    const buffer = await globalThis.crypto.subtle.digest("SHA-1", data);
    return new Uint8Array(buffer);
  }
  return sha1Sync(data);
}

// Custom zip.js Reader backed by HTTP Range requests (206 Partial Content).
// Extends BlobReader so zip.js's internal `readable` stream getter is inherited.
class HttpRangeReader extends BlobReader {
  constructor(url, size) {
    super(new Blob());
    this.url = url;
    this.size = size;
  }
  async readUint8Array(offset, length) {
    if (length <= 0 || offset >= this.size) return new Uint8Array(0);
    const end = Math.min(offset + length - 1, this.size - 1);
    const res = await fetch(this.url, {
      credentials: "same-origin",
      headers: { Range: `bytes=${offset}-${end}` },
    });
    if (!res.ok && res.status !== 206) {
      throw new Error(`Could not read EPUB range (HTTP ${res.status}).`);
    }
    const buf = await res.arrayBuffer();
    if (res.status === 200) {
      return new Uint8Array(buf.slice(offset, end + 1));
    }
    return new Uint8Array(buf);
  }
}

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

async function openZipReader(fileUrl) {
  configure({ useWebWorkers: false });
  try {
    const head = await fetch(fileUrl, {
      method: "HEAD",
      credentials: "same-origin",
    });
    if (head.ok) {
      const acceptRanges = (head.headers.get("Accept-Ranges") || "").toLowerCase();
      const size = Number(head.headers.get("Content-Length") || "0");
      if (acceptRanges.includes("bytes") && size > RANGE_THRESHOLD_BYTES) {
        return new ZipReader(new HttpRangeReader(fileUrl, size));
      }
    }
  } catch {
    // Fall through to full fetch.
  }
  const res = await fetch(fileUrl, { credentials: "same-origin" });
  if (!res.ok) {
    throw new Error(`Could not load EPUB (HTTP ${res.status}).`);
  }
  const blob = await res.blob();
  return new ZipReader(new BlobReader(blob));
}

async function makeSafeZipLoader(fileUrl) {
  const reader = await openZipReader(fileUrl);
  const entries = await reader.getEntries();
  const map = new Map(entries.map((entry) => [entry.filename, entry]));

  const loadText = async (name) => {
    const entry = map.get(name);
    if (!entry) return null;
    const text = await entry.getData(new TextWriter());
    return isMarkupPath(name)
      ? stripScriptsFromMarkup(text, "application/xhtml+xml")
      : text;
  };

  const loadBlob = async (name, type) => {
    const entry = map.get(name);
    if (!entry) return null;
    if (isMarkupPath(name)) {
      const text = await entry.getData(new TextWriter());
      const clean = stripScriptsFromMarkup(
        text,
        type || "application/xhtml+xml"
      );
      return new Blob([clean], { type: type || "application/xhtml+xml" });
    }
    return entry.getData(new BlobWriter(type));
  };

  const getSize = (name) => map.get(name)?.uncompressedSize ?? 0;
  return { entries, loadText, loadBlob, getSize, sha1: safeSha1, zipReader: reader };
}

function flattenToc(items, depth = 0, out = []) {
  for (const item of items || []) {
    if (item.label && item.href) {
      out.push({
        label: String(item.label).trim(),
        href: String(item.href),
        depth,
      });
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
  if (active.container && active.onStageClick) {
    active.container.removeEventListener("click", active.onStageClick);
  }
  try {
    active.paginator?.destroy?.();
  } catch {}
  try {
    active.book?.destroy?.();
  } catch {}
  try {
    active.zipReader?.close?.();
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
  onToggleChrome,
  onError
) {
  unmount_reader();
  const state = {
    cancelled: false,
    container: null,
    book: null,
    zipReader: null,
    paginator: null,
    sectionProgress: null,
    tocProgress: null,
    fontSize: fontSize || 18,
    onKey: null,
    onStageClick: null,
    lastSwipeAt: 0,
  };
  active = state;

  const start = async () => {
    await new Promise((r) => requestAnimationFrame(r));
    if (state.cancelled) return;
    const container = document.getElementById(containerId);
    if (!container) {
      onError("Reader container not found.");
      return;
    }
    state.container = container;
    container.replaceChildren();

    const loader = await makeSafeZipLoader(fileUrl);
    if (state.cancelled) {
      loader.zipReader?.close?.();
      return;
    }
    state.zipReader = loader.zipReader;

    const book = await new EPUB(loader).init();
    if (state.cancelled) {
      book.destroy?.();
      loader.zipReader?.close?.();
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
    paginator.setAttribute(
      "flow",
      flow === "scrolled" ? "scrolled" : "paginated"
    );
    paginator.setAttribute("gap", "5%");
    paginator.setAttribute("max-inline-size", "720px");
    state.paginator = paginator;

    const isRtl = () => (book.dir || "").toLowerCase() === "rtl";
    const turnLeft = () => (isRtl() ? paginator.next() : paginator.prev());
    const turnRight = () => (isRtl() ? paginator.prev() : paginator.next());

    const handleTapRatio = (ratio) => {
      const scrolled = paginator.getAttribute("flow") === "scrolled";
      if (scrolled) {
        if (ratio >= 0.25 && ratio <= 0.75) onToggleChrome?.();
        return;
      }
      if (ratio < 0.33) turnLeft();
      else if (ratio > 0.67) turnRight();
      else onToggleChrome?.();
    };

    const onStageClick = (e) => {
      if (Date.now() - state.lastSwipeAt < 350) return;
      if (e.target !== container && e.target !== paginator) return;
      const stageRect = container.getBoundingClientRect();
      if (stageRect.width <= 0) return;
      handleTapRatio((e.clientX - stageRect.left) / stageRect.width);
    };
    state.onStageClick = onStageClick;
    container.addEventListener("click", onStageClick);

    const handleKey = (e) => {
      if (
        e.target &&
        (e.target.tagName === "INPUT" || e.target.tagName === "TEXTAREA")
      ) {
        return;
      }
      if (e.key === "ArrowLeft" || e.key === "PageUp") {
        e.preventDefault();
        turnLeft();
      } else if (
        e.key === "ArrowRight" ||
        e.key === "PageDown" ||
        e.key === " "
      ) {
        e.preventDefault();
        turnRight();
      }
    };
    state.onKey = handleKey;
    window.addEventListener("keydown", handleKey);

    paginator.addEventListener("load", (e) => {
      const { doc } = e.detail;
      if (!doc) return;
      doc.addEventListener("keydown", handleKey);

      let touchStart = null;
      doc.addEventListener(
        "touchstart",
        (te) => {
          if (te.touches.length !== 1) {
            touchStart = null;
            return;
          }
          const t = te.touches[0];
          touchStart = { x: t.screenX, y: t.screenY, time: Date.now() };
        },
        { passive: true }
      );
      doc.addEventListener(
        "touchend",
        (te) => {
          if (!touchStart || te.changedTouches.length !== 1) return;
          const t = te.changedTouches[0];
          const dx = t.screenX - touchStart.x;
          const dy = t.screenY - touchStart.y;
          const dt = Date.now() - touchStart.time;
          touchStart = null;
          if (
            paginator.getAttribute("flow") !== "scrolled" &&
            dt < 600 &&
            Math.abs(dx) >= 45 &&
            Math.abs(dx) > Math.abs(dy) * 1.4
          ) {
            state.lastSwipeAt = Date.now();
            if (dx < 0) turnRight();
            else turnLeft();
          }
        },
        { passive: true }
      );

      doc.addEventListener("click", (ce) => {
        if (ce.defaultPrevented || Date.now() - state.lastSwipeAt < 350) return;
        const sel = doc.getSelection?.();
        if (sel && sel.toString().trim().length > 0) return;
        const target = ce.target;
        if (
          target?.closest?.(
            'a, button, input, select, textarea, label, summary, details, audio, video, [role="button"], [role="link"]'
          )
        ) {
          return;
        }
        const frame = doc.defaultView?.frameElement;
        const stageRect = container.getBoundingClientRect();
        if (stageRect.width <= 0) return;
        const screenX = frame
          ? frame.getBoundingClientRect().left + ce.clientX
          : ce.clientX;
        handleTapRatio((screenX - stageRect.left) / stageRect.width);
      });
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
        cfi =
          base && range ? CFI.joinIndir(base, CFI.fromRange(range)) : base || "";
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
  active.paginator.setAttribute(
    "flow",
    flow === "scrolled" ? "scrolled" : "paginated"
  );
}
