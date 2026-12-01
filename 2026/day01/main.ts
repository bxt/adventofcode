import { readFile } from "node:fs/promises";

const input = await readFile("input.txt", "utf8");
const lines = input.split("\n").filter((x: string) => x);

const counts = new Map();

for (const line of lines) {
  const old = counts.get(line) ?? 0;
  counts.set(line, old + 1);
}

const sortedCounts = [...counts.entries()].toSorted(([_, a], [__, b]) => b - a);

const multiplyCounts = (x: [string, unknown][]) =>
  x.map(([v]) => parseInt(v, 10)).reduce((a, b) => a * b, 1);

const topTheeMultiplied = multiplyCounts(sortedCounts.slice(0, 3));
console.log(topTheeMultiplied);

const lastTheeMultiplied = multiplyCounts(sortedCounts.slice(-3));
console.log(lastTheeMultiplied);
