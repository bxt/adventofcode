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

  const [x1, y1] = grid.placeOf(1);
  const [x2, y2] = grid.placeOf(2);
  const [x3, y3] = grid.placeOf(3);

  const [[ax1, ay1], [ax2, ay2], [ax3, ay3]] = alignment;

  console.log({ x1, x2, x3, y1, y2, y3 });
  console.log({ ax1, ax2, ax3, ay1, ay2, ay3 });

  /**
   * LGS:
   * dx + fxx * x1 + fyx * y1 = ax1
   * dx + fxx * x2 + fyx * y2 = ax2
   * dx + fxx * x3 + fyx * y3 = ax3
   * dy + fxy * x1 + fyy * y1 = ay1
   * dy + fxy * x2 + fyy * y2 = ay2
   * dy + fxy * x3 + fyy * y3 = ay3
   *
   * 1 x1 y1 | ax1
   * 1 x2 y2 | ax2
   * 1 x3 y3 | ax3
   *
   * 1 x1 y1 | ax1
   * 0 x2-x1 y2-y1 | ax2-ax1
   * 0 x3-x1 y3-y1 | ax3-ax1
   *
   * 1 x1 y1 | ax1
   * 0 x2-x1 y2-y1 | ax2-ax1
   * 0 1 (y3-y1)/(x3-x1) | (ax3-ax1)/(x3-x1)
   *
   * I   1 x1 y1 | ax1
   * II  0 1 (y2-y1)/(x2-x1) | (ax2-ax1)/(x2-x1)
   * III 0 1 (y3-y1)/(x3-x1) | (ax3-ax1)/(x3-x1)
   *
   * III 0 0 1 | ((ax3-ax1)/(x3-x1)-(ax2-ax1)/(x2-x1))/((y3-y1)/(x3-x1)-(y2-y1)/(x2-x1))
   *
   * fyx = ((ax3-ax1)/(x3-x1)-(ax2-ax1)/(x2-x1))/((y3-y1)/(x3-x1)-(y2-y1)/(x2-x1))
   * fxx = (ax2-ax1)/(x2-x1) - (y2-y1)/(x2-x1) * fyx
   * dx = ax1 - fxx * x1 - fyx * y1
   *
   *
   * fyx = (ax3-ax1)/(x3-x1)-ax2-ax1-(x2-x1)*(ax3-ax1)/(x3-x1)/((y3-y1)/(x3-x1)-y2-y1-(x2-x1)*(y3-y1)/(x3-x1))
   * fxx = ax2-ax1-(x2-x1)*(ax3-ax1)/(x3-x1)-(y2-y1-(x2-x1)*(y3-y1)/(x3-x1))*fyx
   * dx = ax1-fxx/x1-fxy/y1
   */

  console.log((y3 - y1) / (x3 - x1) - (y2 - y1) / (x2 - x1));

  const fyx =
    ((ax3 - ax1) / (x3 - x1) - (ax2 - ax1) / (x2 - x1)) /
    ((y3 - y1) / (x3 - x1) - (y2 - y1) / (x2 - x1));
  const fxx = (ax2 - ax1) / (x2 - x1) - ((y2 - y1) / (x2 - x1)) * fyx;
  const dx = ax1 - fxx * x1 - fyx * y1;

  const fyy =
    ((ay3 - ay1) / (x3 - x1) - (ay2 - ay1) / (x2 - x1)) /
    ((y3 - y1) / (x3 - x1) - (y2 - y1) / (x2 - x1));
  const fxy = (ay2 - ay1) / (x2 - x1) - ((y2 - y1) / (x2 - x1)) * fyy;
  const dy = ay1 - fxy * x1 - fyy * y1;

  console.log({ dx, fxx, fyx, dy, fxy, fyy });

  const [xTarget, yTarget] = grid.placeOf(target);
  console.log({ xTarget, yTarget });

  const xTargetNew = dx + fxx * xTarget + fyx * yTarget;
  const yTargetNew = dy + fxy * xTarget + fyy * yTarget;

  // assert.strictEqual(dx + fxx * x1 + fyx * y1, 47);
  // assert.strictEqual(dy + fxy * x1 + fyy * y1, 30);
  // assert.strictEqual(dx + fxx * x2 + fyx * y2, 29);
  // assert.strictEqual(dy + fxy * x2 + fyy * y2, 59);
  // assert.strictEqual(dx + fxx * x3 + fyx * y3, 56);
  // assert.strictEqual(dy + fxy * x3 + fyy * y3, 35);

  return [middle, `${xTargetNew}-${yTargetNew}`];
}

const exampleInput = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3\n";
const exampleAlignment: Alignment = [
  [11, 20],
  [10, 22],
  [12, 20],
];

assert.strictEqual(solve(exampleInput, exampleAlignment, 7)[0], 6);

const inputAlignment: Alignment = [
  [47, 30],
  [29, 59],
  [56, 35],
];

console.log(solve(input, inputAlignment, 2026));
