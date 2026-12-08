import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

function fail(message?: string): never {
  throw new Error(message ?? "Unexpected failure");
}

const input: string = (await readFile("input.txt", "utf8")).trim();

function parse(hintsString: string) {
  const lines = hintsString.trim().split("\n");
  const hints = lines.flatMap((line) => {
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
  return hints;
}

function solve(positionsString: string): Record<string, [number, number]> {
  let hints = parse(positionsString);

  const positionMap: Record<string, [number, number]> = {};

  let previousHintLength = Infinity;
  const hintWasUsed = false;

  while (hints.length !== previousHintLength) {
    previousHintLength = hints.length;
    hints = hints.filter((hint): boolean => {
      if (hint.type === "absolute") {
        positionMap[hint.id] = [hint.x, hint.y];
        return hintWasUsed;
      } else if (hint.type === "relative") {
        const idPosition = positionMap[hint.id];
        const fromPosition = positionMap[hint.from];
        if (idPosition && fromPosition) {
          console.log("redundant relative");
          return hintWasUsed; // redundant
        } else if (idPosition) {
          const [x1, y1] = idPosition;
          const { x: x2, y: y2 } = hint;
          positionMap[hint.from] = [x1 - x2, y1 - y2];
          return hintWasUsed;
        } else if (fromPosition) {
          const [x1, y1] = fromPosition;
          const { x: x2, y: y2 } = hint;
          positionMap[hint.id] = [x1 + x2, y1 + y2];
          return hintWasUsed;
        } else {
          return !hintWasUsed;
        }
      } else if (hint.type === "between") {
        const idPosition = positionMap[hint.id];
        const aPosition = positionMap[hint.a];
        const bPosition = positionMap[hint.b];
        if (aPosition && bPosition && idPosition) {
          console.log("redundant between");
          return hintWasUsed; // redundant
        } else if (aPosition && bPosition) {
          const [xA, yA] = aPosition;
          const [xB, yB] = bPosition;
          const xM = (xA + xB) / 2;
          const yM = (yA + yB) / 2;
          positionMap[hint.id] = [xM, yM];
          return hintWasUsed;
        } else if (aPosition && idPosition) {
          const [xA, yA] = aPosition;
          const [xM, yM] = idPosition;
          const xB = xM * 2 - xA;
          const yB = yM * 2 - yA;
          positionMap[hint.b] = [xB, yB];
          return hintWasUsed;
        } else if (bPosition && idPosition) {
          const [xB, yB] = bPosition;
          const [xM, yM] = idPosition;
          const xA = xM * 2 - xB;
          const yA = yM * 2 - yB;
          positionMap[hint.a] = [xA, yA];
          return hintWasUsed;
        } else {
          return !hintWasUsed;
        }
      } else {
        const unknownHint: never = hint;
        throw new Error(`Unknown hint: ${JSON.stringify(unknownHint)}`);
      }
    });
  }

  return positionMap;
}

const exampleInput =
  "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B\n";

assert.deepStrictEqual(solve(exampleInput)["SHOVEL"], [10185, 13797]);

const positionMapOfInpout = solve(input);

console.log(positionMapOfInpout["SHOVEL"].join());
