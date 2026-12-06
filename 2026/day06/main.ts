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

type Alignment = [Place, Place, Place];

function solve(
  linksString: string,
  alignment: Alignment,
  target: number,
): [number, string] {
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
  }

  const size = grid.placedCount;

  if (size % 2 !== 1) {
    throw new Error(`No middle in grid of size ${size}`);
  }

  const center = Math.floor(size / 2);

  out: for (let y = 0; ; y++) {
    for (let x = 0; x < size; x++) {
      const point = grid.at([x, y]);
      const frontier: Set<number> = (
        neighbours.get(point) ?? fail()
      ).difference(grid.elementsPlaced);
      if (frontier.size === 0) {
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

  const middle = grid.at([center, center]);

  const p1 = grid.placeOf(1);
  const p2 = grid.placeOf(2);
  const p3 = grid.placeOf(3);
  const places: [Place, Place, Place] = [p1, p2, p3];

  const [[ax1, ay1], [ax2, ay2], [ax3, ay3]] = alignment;

  const shift = (
    [[x1, y1], [x2, y2], [x3, y3]]: [Place, Place, Place],
    [a1, a2, a3]: [number, number, number],
  ) => {
    const fy =
      ((a1 - a2) / (x1 - x2) - (a3 - a2) / (x3 - x2)) /
      ((y1 - y2) / (x1 - x2) - (y3 - y2) / (x3 - x2));
    const fx = (a3 - a2) / (x3 - x2) - ((y3 - y2) / (x3 - x2)) * fy;
    const d = a2 - fx * x2 - fy * y2;
    return { fx, fy, d };
  };

  const { fx: fxx, fy: fyx, d: dx } = shift(places, [ax1, ax2, ax3]);
  const { fx: fxy, fy: fyy, d: dy } = shift(places, [ay1, ay2, ay3]);

  const [xTarget, yTarget] = grid.placeOf(target);

  const xTargetNew = fxx * xTarget + fyx * yTarget + dx;
  const yTargetNew = fxy * xTarget + fyy * yTarget + dy;

  return [middle, `${xTargetNew},${yTargetNew}`];
}

const exampleInput = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3\n";
const exampleAlignment: Alignment = [
  [11, 20],
  [10, 22],
  [12, 20],
];

assert.deepStrictEqual(solve(exampleInput, exampleAlignment, 7), [6, "12,22"]);

const inputAlignment: Alignment = [
  [47, 30],
  [29, 59],
  [56, 35],
];

for (const part of solve(input, inputAlignment, 2026)) {
  console.log(part);
}
