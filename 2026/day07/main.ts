import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

function fail(message?: string): never {
  throw new Error(message ?? "Unexpected failure");
}

const input: string = (await readFile("input.txt", "utf8")).trim();

type Hint =
  | { type: "absolute"; id: string; x: number; y: number }
  | { type: "relative"; id: string; x: number; y: number; from: string }
  | { type: "between"; id: string; a: string; b: string };

function parse(hintsString: string): Hint[] {
  const lines = hintsString.trim().split("\n");
  const hints = lines.flatMap((line): Hint => {
    {
      const absoluteMatch = line.match(/([A-Z]+) is at ([-+]?\d+),([-+]?\d+)/);
      if (absoluteMatch) {
        const [_, id, xString, yString] = absoluteMatch;
        const x = parseInt(xString, 10);
        const y = parseInt(yString, 10);
        return { type: "absolute", id, x, y };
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
        return { type: "relative", id, x, y, from };
      }
    }
    {
      const betweenMatch = line.match(
        /([A-Z]+) is between ([A-Z]+) and ([A-Z]+)/,
      );
      if (betweenMatch) {
        const [_, id, a, b] = betweenMatch;
        return { type: "between", id, a, b };
      }
    }
    throw new Error(`Line parse failed for ${JSON.stringify(line)}`);
  });
  return hints;
}

/*
 * More ideas for solving:
 * - Transitive relatives that add up to 0,0 are an alias
 * - "B is between A and C" and "C is between B and D" is a chain A-B-C-D where we can gather B and C when A and D are known
 * - ... and works with even longer chains as well.
 * - Maybe we renamed X along the way?
 */

function applyAlias(hints: Hint[], old: string, now: string) {
  console.log(`${old} is ${now}`);
  for (const hint of hints) {
    if (hint.id === old) hint.id = now;
    if (hint.type === "absolute") {
      // cool, just id
    } else if (hint.type === "relative") {
      if (hint.from === old) hint.from = now;
    } else if (hint.type === "between") {
      if (hint.a === old) hint.a = now;
      if (hint.b === old) hint.b = now;
    } else {
      const unknownHint: never = hint;
      throw new Error(`Unknown hint: ${JSON.stringify(unknownHint)}`);
    }
  }
}

function applyMidpointAliases(hints: Hint[]): boolean {
  console.log("applyMidpointAliases...");
  let didSomething = false;
  aliasing: while (true) {
    const potentialAliasHints: Record<string, string> = {};

    for (let i = 0; i < hints.length; i++) {
      const hint = hints[i];
      if (hint.type !== "between") continue;

      const bAlias = potentialAliasHints[`${hint.id}-${hint.a}`];
      if (bAlias) {
        hints.splice(i, 1);
        applyAlias(hints, hint.b, bAlias);
        didSomething = true;
        continue aliasing;
      }
      const aAlias = potentialAliasHints[`${hint.id}-${hint.b}`];
      if (aAlias) {
        hints.splice(i, 1);
        applyAlias(hints, hint.a, aAlias);
        didSomething = true;
        continue aliasing;
      }
      potentialAliasHints[`${hint.id}-${hint.b}`] = hint.a;
      potentialAliasHints[`${hint.id}-${hint.a}`] = hint.b;
    }
    break;
  }
  return didSomething;
}

function applyPositionAliases(
  hints: Hint[],
  positionMap: Record<string, [number, number]>,
): boolean {
  console.log("applyPositionAliases...");
  const groups = Object.groupBy(Object.keys(positionMap), (key) =>
    positionMap[key].join(),
  );
  let didSomething = false;
  for (const group of Object.values(groups)) {
    if (group && group.length > 1) {
      const [now, ...olds] = group;
      for (const old of olds) {
        delete positionMap[old];
        applyAlias(hints, old, now);
      }
      didSomething = true;
    }
  }
  return didSomething;
}

function solve(positionsString: string): Record<string, [number, number]> {
  let hints = parse(positionsString);

  console.log({ initialHintsLength: hints.length });

  applyMidpointAliases(hints);

  const positionMap: Record<string, [number, number]> = {};

  do {
    let previousHintLength = Infinity;
    const hintWasUsed = false;

    while (hints.length !== previousHintLength) {
      previousHintLength = hints.length;
      console.log({ previousHintLength });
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
  } while (
    applyPositionAliases(hints, positionMap) ||
    applyMidpointAliases(hints)
  );

  console.log(JSON.stringify({ positionMap, hints }, null, 2));

  console.log("#########");

  for (const known of Object.keys(positionMap)) {
    console.log(`POS -> ${known};`);
  }

  for (let i = 0; i < hints.length; i++) {
    const hint = hints[i];
    if (hint.type === "absolute") {
      throw new Error("should be filtered out?");
    } else if (hint.type === "relative") {
      console.log(`${hint.id} -> ${hint.from};`);
    } else if (hint.type === "between") {
      console.log(`${hint.id} -> hint${i};`);
      console.log(`${hint.a} -> hint${i};`);
      console.log(`${hint.b} -> hint${i};`);
    } else {
      const unknownHint: never = hint;
      throw new Error(`Unknown hint: ${JSON.stringify(unknownHint)}`);
    }
  }

  console.log("#########");

  return positionMap;
}

const exampleInput =
  "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B\n";

assert.deepStrictEqual(solve(exampleInput)["SHOVEL"], [10185, 13797]);

const positionMapOfInpout = solve(input);

console.log(positionMapOfInpout["SHOVEL"].join());
console.log(positionMapOfInpout["X"]?.join());
