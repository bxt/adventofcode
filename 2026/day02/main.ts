import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input = await readFile("input.txt", "utf8");

const pattern = "roygbv";

function lettersToIndices(letters: string): number[] {
  return [...letters].flatMap((letter) => {
    const newIndex = pattern.indexOf(letter);
    if (newIndex === -1) return [];
    return [newIndex];
  });
}

function indexDistance(from: number, to: number): number {
  const diff = to - from;
  return diff <= 0 ? diff + pattern.length : diff;
}

function distance(letters: string): number {
  let currentIndex = 0;
  let distance = 0;

  for (const newIndex of lettersToIndices(letters)) {
    distance += indexDistance(currentIndex, newIndex);
    currentIndex = newIndex;
  }

  return distance;
}

assert.strictEqual(distance("obbvb"), 16);
assert.strictEqual(distance("roygbv"), 11);
assert.strictEqual(distance("vbgyor"), 30);
assert.strictEqual(distance("vvvvvv"), 35);

console.log(distance(input));

function maxDistance(letters: string): number {
  const counts = new Map();

  for (const index of lettersToIndices(letters)) {
    const old = counts.get(index) ?? 0;
    counts.set(index, old + 1);
  }

  let currentIndex = 0;
  let distance = 0;

  while (counts.size > 0) {
    let bestIndex = -1;
    let bestDistance = -1;

    for (const newIndex of counts.keys()) {
      const candidate = indexDistance(currentIndex, newIndex);
      if (candidate > bestDistance) {
        bestIndex = newIndex;
        bestDistance = candidate;
      }
    }

    distance += bestDistance;
    currentIndex = bestIndex;

    distance += pattern.length * (counts.get(bestIndex) - 1);
    counts.delete(bestIndex);
  }

  return distance;
}

assert.strictEqual(maxDistance("rybryb"), 32);
assert.strictEqual(maxDistance("vrvbvg"), 33);
assert.strictEqual(maxDistance("groovyyoyo"), 55);
assert.strictEqual(maxDistance("roygbvroygbvroygbv"), 103);

console.log(maxDistance(input));
