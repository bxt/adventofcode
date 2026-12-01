import { readFile } from "node:fs/promises";

const input = await readFile("input.txt", "utf8");
const lines = input.split("\n");

const counts = new Map();

for (const line of lines) {
  const old = counts.get(line) ?? 0;
  counts.set(line, old + 1);
}

const topTheeMultiplied = [...counts.entries()]
  .toSorted(([_, a], [__, b]) => b - a)
  .slice(0, 3)
  .map(([v]) => parseInt(v, 10))
  .reduce((a, b) => a * b, 1);

console.log(topTheeMultiplied);
