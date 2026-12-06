import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

function fail(message?: string): never {
  throw new Error(message ?? "Unexpected failure");
}

const input: string = (await readFile("input.txt", "utf8")).trim();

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

  // console.log(links);
  const neighbours = new Map<number, Set<number>>();
  for (const [source, target] of links) {
    neighbours.getOrInsert(source, new Set()).add(target);
    neighbours.getOrInsert(target, new Set()).add(source);
  }

  // console.log(neighbours);

  const topLeft = neighbours.entries().find(([, others]) => others.size === 2);
  if (!topLeft) throw new Error("No corner found");
  // console.log(topLeft);

  const diagonal = [topLeft[0]];
  const used = new Set<number>();

  while (true) {
    const lastDiagonal = diagonal.at(-1) ?? fail("No diagonal?");
    const nextTwo = (neighbours.get(lastDiagonal) ?? fail()).difference(used);
    if (nextTwo.size === 0) break;
    if (nextTwo.size !== 2) {
      throw new Error(`Unexpected frontier shape at ${lastDiagonal}`);
    }
    const [nextA, nextB] = nextTwo;
    used.add(nextA);
    used.add(nextB);
    const neighboursA = neighbours.get(nextA) ?? fail();
    const neighboursB = neighbours.get(nextB) ?? fail();
    const nextDiagonal = neighboursA
      .intersection(neighboursB)
      .difference(new Set([lastDiagonal]));
    if (nextDiagonal.size !== 1) {
      throw new Error(
        `No clear diagonal at ${nextA} & ${nextB} (got ${JSON.stringify(nextDiagonal)})`,
      );
    }
    diagonal.push(nextDiagonal.values().next().value ?? fail());
  }

  if (diagonal.length % 2 !== 1) {
    throw new Error(`No middle in diagonal of length ${diagonal.length}`);
  }

  return diagonal[Math.floor(diagonal.length / 2)];
}

assert.strictEqual(solve("7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3\n"), 6);

console.log(solve(input));
