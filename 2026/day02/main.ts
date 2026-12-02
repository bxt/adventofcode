import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input = await readFile("input.txt", "utf8");
const inputLetters = input.split("");

const pattern = "roygbv";

function distance(letters: string): number {
  let currentIndex = 0;
  let distance = 0;

  for (const letter of letters) {
    const newIndex = pattern.indexOf(letter);
    if (newIndex === -1) continue;
    const diff = newIndex - currentIndex;
    distance += diff;
    if (diff <= 0) distance += pattern.length;
    currentIndex = newIndex;
  }

  return distance;
}

assert.strictEqual(distance("obbvb"), 16);
assert.strictEqual(distance("roygbv"), 11);
assert.strictEqual(distance("vbgyor"), 30);
assert.strictEqual(distance("vvvvvv"), 35);

console.log(distance(inputLetters));
