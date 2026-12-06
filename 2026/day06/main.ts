import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

function fail(message?: string): never {
  throw new Error(message ?? "Unexpected failure");
}

const input: string = (await readFile("input.txt", "utf8")).trim();

type Place = [number, number];

class Grid<T> {
  elementsPlaced: Map<T, Place> = new Map();
  placeToElement: Map<string, T> = new Map();

  set(t: T, [x, y]: Place) {
    this.elementsPlaced.set(t, [x, y]);
    this.placeToElement.set(`${x},${y}`, t);
  }

  placeOf(t: T): Place {
    return this.elementsPlaced.get(t) ?? fail(`element ${t} not found`);
  }

  at([x, y]: Place): T {
    const element = this.placeToElement.get(`${x},${y}`);
    return element ?? fail(`element at ${x},${y} not found`);
  }

  get placedCount(): number {
    return this.elementsPlaced.size;
  }
}

function solve(linksString: string): number {
  const lines = linksString.trim().split("\n");
  const links = lines.flatMap((line) => {
    const match = line.match(/(\d+)-((\d+,)*\d+)/);
    if (!match) {
      throw new Error(`Line parse failed for ${JSON.stringify(line)}`);
    }
    const source = parseInt(match[1], 10);
    const targets = match[2].split(",").map((t) => parseInt(t, 10));
    const lineLinks = targets.map((t) => [source, t]);
    return lineLinks;
  });

  const neighbours = new Map<number, Set<number>>();
  for (const [source, target] of links) {
    neighbours.getOrInsert(source, new Set()).add(target);
    neighbours.getOrInsert(target, new Set()).add(source);
  }

  const topLeft = neighbours.entries().find(([, n]) => n.size === 2)?.[0];
  if (!topLeft) throw new Error("No corner found");
  // console.log(topLeft);

  const grid = new Grid<number>();

  let point = topLeft;
  for (let x = 0; ; x++) {
    grid.set(point, [x, 0]);
    if (point !== topLeft && (neighbours.get(point) ?? fail()).size == 2) break;
    const frontier: Set<number> = (neighbours.get(point) ?? fail()).difference(
      grid.elementsPlaced,
    );
    point =
      frontier.values().find((n) => (neighbours.get(n) ?? fail()).size <= 3) ??
      fail(`No next candidate for ${point}`);

    // console.log({ frontier, point });
  }

  const size = grid.placedCount;

  if (size % 2 !== 1) {
    throw new Error(`No middle in grid of size ${size}`);
  }

  const center = Math.floor(size / 2);
  // console.log({ center, size });

  out: for (let y = 0; ; y++) {
    for (let x = 0; x < size; x++) {
      const point = grid.at([x, y]);
      const frontier: Set<number> = (
        neighbours.get(point) ?? fail()
      ).difference(grid.elementsPlaced);
      // console.log({ point, x, y, frontier });
      if (frontier.size === 0) {
        // console.log(`Stopped at ${point} (${x},${y})`);
        break out;
      }
      if (frontier.size !== 1) {
        throw new Error(
          `Weird frontier.size of ${frontier.size} at ${point} (${x},${y})`,
        );
      }
      const downOne = frontier.values().next().value ?? fail();
      grid.set(downOne, [x, y + 1]);
    }
  }

  // console.log({ coordinates });
  // for (const [coord, point] of coordinates) {
  //   console.log(`${point} @ ${coord}`);
  // }

  const middle = grid.at([center, center]);

  return middle;
}

assert.strictEqual(solve("7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3\n"), 6);

console.log(solve(input));
