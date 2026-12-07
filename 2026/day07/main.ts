import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

function fail(message?: string): never {
  throw new Error(message ?? "Unexpected failure");
}

const input: string = (await readFile("input.txt", "utf8")).trim();

function parse(positionsString: string) {
  const lines = positionsString.trim().split("\n");
  const positions = lines.flatMap((line) => {
    {
      const absoluteMatch = line.match(/([A-Z]+) is at ([-+]?\d+),([-+]?\d+)/);
      if (absoluteMatch) {
        const [_, id, xString, yString] = absoluteMatch;
        const x = parseInt(xString, 10);
        const y = parseInt(yString, 10);
        return { type: "absolute", id, x, y } as const;
      }
    }
    {
      const relativeMatch = line.match(
        /([A-Z]+) is ([-+]?\d+),([-+]?\d+) from ([A-Z]+)/,
      );
      if (relativeMatch) {
        const [_, id, xString, yString, from] = relativeMatch;
        const x = parseInt(xString, 10);
        const y = parseInt(yString, 10);
        return { type: "relative", id, x, y, from } as const;
      }
    }
    {
      const betweenMatch = line.match(
        /([A-Z]+) is between ([A-Z]+) and ([A-Z]+)/,
      );
      if (betweenMatch) {
        const [_, id, a, b] = betweenMatch;
        return { type: "between", id, a, b } as const;
      }
    }
    throw new Error(`Line parse failed for ${JSON.stringify(line)}`);
  });
  return positions;
}

function solve(positionsString: string): string {
  const positions = parse(positionsString);

  const positionMap = new Map<string, (typeof positions)[number]>();
  for (const link of positions) {
    positionMap.set(link.id, link);
  }

  const toResolve = ["SHOVEL"];

  while (toResolve.length) {
    const id = toResolve.pop() ?? fail();
    const hint = positionMap.get(id) ?? fail();
    if (hint.type === "absolute") {
      // cool, done!
    } else if (hint.type === "relative") {
      const fromHint = positionMap.get(hint.from) ?? fail();
      if (fromHint.type !== "absolute") {
        toResolve.push(id);
        toResolve.push(hint.from);
        continue;
      } else {
        const { x: x1, y: y1 } = fromHint;
        const { x: x2, y: y2 } = hint;
        positionMap.set(id, { type: "absolute", id, x: x1 + x2, y: y1 + y2 });
      }
    } else if (hint.type === "between") {
      const aHint = positionMap.get(hint.a) ?? fail();
      const bHint = positionMap.get(hint.b) ?? fail();
      if (aHint.type === "absolute" && bHint.type === "absolute") {
        const { x: x1, y: y1 } = aHint;
        const { x: x2, y: y2 } = bHint;
        const x = (x1 + x2) / 2;
        const y = (y1 + y2) / 2;
        positionMap.set(id, { type: "absolute", id, x, y });
      } else {
        toResolve.push(id);
        if (aHint.type !== "absolute") toResolve.push(hint.a);
        if (bHint.type !== "absolute") toResolve.push(hint.b);
      }
    } else {
      const unknownHint: never = hint;
      throw new Error(`Unknown hint: ${JSON.stringify(unknownHint)}`);
    }
  }

  const showelHint = positionMap.get("SHOVEL") ?? fail();
  if (showelHint.type !== "absolute") throw new Error("Huh?");

  return `${showelHint.x},${showelHint.y}`;
}

const exampleInput =
  "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B\n";

assert.deepStrictEqual(solve(exampleInput), "10185,13797");

console.log(solve(input));
