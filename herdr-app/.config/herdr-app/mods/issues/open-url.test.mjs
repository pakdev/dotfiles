import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { runInNewContext } from "node:vm";

// Evaluate the viewer without Herdr's native-only UI imports.
const viewer = readFileSync(new URL("./viewer.js", import.meta.url), "utf8")
  .replace(/^import .*;\n/gm, "").replace(/^export /gm, "");
function opening(platform, url) {
  const calls = [];
  runInNewContext(`${viewer}\nopenUrl(url);`, {
    url, window: () => ({ platform }),
    exec: (command, args) => {
      calls.push([command, Array.from(args)]);
      return Promise.resolve({ code: 0, stdout: "", stderr: "" });
    },
  });
  return calls;
}

const url = "https://github.com/ni/nigel-skills/pull/306?x=1&y='two'";
test("macOS opens GitHub URLs and image paths directly with open", () => {
  for (const target of [url, "/tmp/issue image (1).png"])
    assert.deepEqual(opening("macos", target), [["open", [target]]]);
});
test("Linux uses xdg-open without a shell", () => {
  assert.deepEqual(opening("linux", url), [["xdg-open", [url]]]);
});
test("Windows keeps URLs intact and converts image path separators", () => {
  assert.deepEqual(opening("windows", url), [["explorer.exe", [url]]]);
  assert.deepEqual(opening("windows", "C:/issue images/one.png"), [["explorer.exe", ["C:\\issue images\\one.png"]]]);
});
