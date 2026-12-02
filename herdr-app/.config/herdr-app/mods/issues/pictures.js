import * as fs from "fs/promises";
import { appHome, exec, window } from "herdr";

// Windows has no sh on PATH; Git for Windows ships one, with sed and curl.
const SH = () => (window()?.platform === "windows" ? "C:/Program Files/Git/bin/sh.exe" : "sh");

// The markdown view draws no images, so the screenshots in issues are cut out
// of the text and drawn between its runs, from a copy in the data folder.
const IMAGE = /(```[\s\S]*?```)|\[?!\[([^\]]*)\]\(<?([^)\s>]+)>?(?:\s+"[^"]*")?\)(?:\]\([^)]*\))?|<img\b([^>]*)>/g;

const MAX_IMAGE_BYTES = 8 * 1024 * 1024;
const MAX_IMAGE_CACHE_BYTES = 64 * 1024 * 1024;
let reservedImageBytes = 0;
function githubImageUrl(value) {
  try {
    const url = new URL(value), host = url.hostname.toLowerCase();
    return url.protocol === "https:" && !url.port && !url.username && !url.password &&
      (host === "github.com" || host.endsWith(".githubusercontent.com") || /^github-production-user-asset-[a-f0-9]+\.s3\.amazonaws\.com$/.test(host)) ? url : null;
  } catch { return null; }
}

// The body as markdown runs and the images between them; code is left alone.
export function blocks(markdown) {
  const out = [];
  let last = 0, m;
  IMAGE.lastIndex = 0;
  while ((m = IMAGE.exec(markdown))) {
    if (m[1]) continue;
    const attrs = m[4] ?? "", src = m[3] ?? /\bsrc=["']([^"']+)["']/.exec(attrs)?.[1];
    const image = src && githubImageUrl(src);
    if (!image) continue;
    out.push({ text: markdown.slice(last, m.index) });
    out.push({ image: image.href, alt: m[2] ?? /\balt=["']([^"']*)["']/.exec(attrs)?.[1] ?? "", width: Number(/\bwidth=["']?(\d+)/.exec(attrs)?.[1]) || null });
    last = m.index + m[0].length;
  }
  out.push({ text: markdown.slice(last) });
  return out.filter((b) => b.image || b.text.trim());
}

// Width and height from the file's own header.
function dimensions(b) {
  const u16 = (i) => (b[i] << 8) | b[i + 1], u32 = (i) => ((b[i] << 24) | (b[i + 1] << 16) | (b[i + 2] << 8) | b[i + 3]) >>> 0;
  const ascii = (from, to) => String.fromCharCode(...b.slice(from, to));
  if (b[0] === 0x89 && ascii(1, 4) === "PNG") return { width: u32(16), height: u32(20) };
  if (ascii(0, 4) === "GIF8") return { width: b[6] | (b[7] << 8), height: b[8] | (b[9] << 8) };
  if (b[0] === 0xff && b[1] === 0xd8) {
    for (let i = 2; i + 9 < b.length;) {
      if (b[i] !== 0xff || b[i + 1] === 0xff) { i++; continue; }
      const marker = b[i + 1];
      if (marker >= 0xc0 && marker <= 0xcf && ![0xc4, 0xc8, 0xcc].includes(marker)) return { width: u16(i + 7), height: u16(i + 5) };
      i += 2 + u16(i + 2);
    }
    return null;
  }
  if (ascii(0, 4) === "RIFF" && ascii(8, 12) === "WEBP") {
    const kind = ascii(12, 16);
    if (kind === "VP8X") return { width: 1 + (b[24] | (b[25] << 8) | (b[26] << 16)), height: 1 + (b[27] | (b[28] << 8) | (b[29] << 16)) };
    if (kind === "VP8 ") return { width: (b[26] | (b[27] << 8)) & 0x3fff, height: (b[28] | (b[29] << 8)) & 0x3fff };
    if (kind === "VP8L") {
      const bits = (b[21] | (b[22] << 8) | (b[23] << 16) | (b[24] << 24)) >>> 0;
      return { width: (bits & 0x3fff) + 1, height: ((bits >>> 14) & 0x3fff) + 1 };
    }
  }
  const text = ascii(0, Math.min(b.length, 2000));
  if (/<svg\b/.test(text)) {
    const w = /<svg[^>]*\bwidth="([\d.]+)/.exec(text)?.[1], h = /<svg[^>]*\bheight="([\d.]+)/.exec(text)?.[1];
    if (w && h) return { width: Math.round(+w), height: Math.round(+h) };
  }
  return null;
}

const pictures = Object.create(null);
const hash = (s) => [...s].reduce((h, c) => (Math.imul(h, 31) + c.charCodeAt(0)) >>> 0, 2166136261).toString(16);

// { path (for image()), file, width, height } once downloaded; null before.
export const picture = (url) => typeof pictures[url] === "object" ? pictures[url] : null;
export const failed = (url) => pictures[url] === "missing";

async function imageCacheSize(dir) {
  let bytes = 0;
  for (const name of await fs.readdir(dir)) {
    const stat = await fs.stat(`${dir}/${name}`).catch(() => null);
    if (name.endsWith(".png") && stat?.isFile()) bytes += stat.size;
  }
  return bytes;
}

async function downloadImage(url, file) {
  const headers = `${file}.headers`;
  let current = githubImageUrl(url);
  try {
    for (let hop = 0; hop < 6; hop++) {
      if (!current) throw new Error("untrusted image URL");
      const auth = current.hostname === "github.com";
      const command = `${auth ? 'gh auth token | sed "s/^/Authorization: token /" | ' : ""}curl -sfS --max-time 30 --max-filesize "$4" --max-redirs 0 ${auth ? "-H @- " : ""}-D "$2" -o "$1" -w "%{http_code}" "$3"`;
      const r = await exec(SH(), ["-c", command, "sh", file, headers, current.href, String(MAX_IMAGE_BYTES)]);
      if (r.code !== 0) throw new Error("download failed");
      const status = Number(String(r.stdout).trim());
      if (status >= 300 && status < 400) {
        const raw = await fs.readFile(headers, "utf8");
        const location = [...raw.matchAll(/^location:\s*(.+)$/gim)].pop()?.[1]?.trim();
        if (!location || hop === 5) throw new Error("too many image redirects");
        current = githubImageUrl(new URL(location, current).href);
        continue;
      }
      if (status < 200 || status >= 300) throw new Error("download failed");
      return;
    }
  } finally {
    await fs.rm(headers, { force: true }).catch(() => {});
  }
  throw new Error("too many image redirects");
}

// Starts the download the first time a URL is asked for: a promise that
// resolves once it's ready or failed.
export function loadPicture(value) {
  const image = githubImageUrl(value);
  if (!image) return null;
  const url = image.href;
  if (pictures[url] !== undefined) return null;
  pictures[url] = "loading";
  return (async () => {
    const path = `data/issues/images/${hash(url)}.png`, file = `${appHome()}/${path}`;
    try {
      if (!await fs.exists(file)) {
        const dir = `${appHome()}/data/issues/images`;
        await fs.mkdir(dir, { recursive: true });
        if (await imageCacheSize(dir) + reservedImageBytes + MAX_IMAGE_BYTES > MAX_IMAGE_CACHE_BYTES) throw new Error("image cache limit reached");
        reservedImageBytes += MAX_IMAGE_BYTES;
        try { await downloadImage(url, file); }
        finally { reservedImageBytes -= MAX_IMAGE_BYTES; }
      }
      const stat = await fs.stat(file);
      if (stat.size > MAX_IMAGE_BYTES) throw new Error("image is too large");
      const size = dimensions(await fs.readFile(file));
      if (!size?.width || !size?.height) throw new Error("not an image");
      pictures[url] = { path, file, ...size };
    } catch {
      await fs.rm(file, { force: true }).catch(() => {});
      pictures[url] = "missing";
    }
  })();
}
