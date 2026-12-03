import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input = await readFile("input.txt", "utf8");

function solve(pattern: string) {
  const lines = pattern.trim().split("\n");

  const sets = lines.map(
    (line: string) => new Set(line.matchAll("#").map((m) => m.index)),
  );

  let squaresStraight = 0;
  let squaresSkewed = 0;

  for (let y1 = 0; y1 < sets.length; y1++) {
    for (const x1 of sets[y1]) {
      for (let y2 = y1; y2 < sets.length; y2++) {
        for (const x2 of sets[y2]) {
          if (x2 <= x1) continue;
          const xDiff = x2 - x1;
          const yDiff = y2 - y1;
          if (
            sets[y1 + xDiff]?.has(x1 - yDiff) &&
            sets[y2 + xDiff]?.has(x2 - yDiff)
          ) {
            if (y2 === y1) squaresStraight++;
            squaresSkewed++;
          }
        }
      }
    }
  }

  return { squaresStraight, squaresSkewed };
}

const oneEach = { squaresStraight: 1, squaresSkewed: 1 };
const onlySkewed = { squaresStraight: 0, squaresSkewed: 1 };
assert.deepStrictEqual(solve("#...#\n.....\n.....\n.....\n#...#"), oneEach);
assert.deepStrictEqual(solve(".#...\n....#\n.....\n#....\n...#."), onlySkewed);
assert.deepStrictEqual(solve("..#..\n.....\n#...#\n.....\n..#.."), onlySkewed);

console.log(solve(input));
