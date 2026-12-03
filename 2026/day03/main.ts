import { readFile } from "node:fs/promises";

const input = await readFile("input.txt", "utf8");

const lines = input.trim().split("\n");

const sets = lines.map(
  (line: string) => new Set(line.matchAll("#").map((m) => m.index)),
);

let squares = 0;

for (let y1 = 0; y1 < sets.length; y1++) {
  for (const x1 of sets[y1]) {
    for (const x2 of sets[y1]) {
      if (x2 <= x1) continue;
      const y2 = y1 + (x2 - x1);
      if (!sets[y2]) continue;
      if (sets[y2].has(x1) && sets[y2].has(x2)) {
        squares++;
      }
    }
  }
}

console.log(squares);
