import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input: string = await readFile("input.txt", "utf8");
const lines = input.trim().split("\n");

function solve(barcode: string): number {
  withNextPatternLength: for (
    let patternLength = 1;
    patternLength < barcode.length;
    patternLength++
  ) {
    for (
      let patternOffset = 0;
      patternOffset < patternLength;
      patternOffset += 1
    ) {
      let letter: string | undefined;
      for (let i = patternOffset; i < barcode.length; i += patternLength) {
        const currentLetter = barcode[i];
        if (currentLetter === "?") continue;
        if (letter) {
          if (letter !== currentLetter) continue withNextPatternLength;
        } else {
          letter = currentLetter;
        }
      }
    }

    return patternLength;
  }
  return barcode.length;
}

assert.strictEqual(solve("rgbrgbrgbr"), 3);
assert.strictEqual(solve("?rv"), 2);
assert.strictEqual(solve("o??v???y"), 5);
assert.strictEqual(solve("??bg?v??"), 4);
assert.strictEqual(solve("??b?????"), 1);
assert.strictEqual(solve("???"), 1);

console.log(lines.map((line) => solve(line)).reduce((acc, n) => acc + n, 0));

const longExample =
  "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r";
assert.strictEqual(solve(longExample), 16);

console.log(solve(lines.join("")));
