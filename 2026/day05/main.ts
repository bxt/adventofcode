import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input: string = (await readFile("input.txt", "utf8")).trim();

const bksp = (display: number): number => Math.floor(display / 10);
assert.strictEqual(bksp(26), 2);
assert.strictEqual(bksp(2), 0);
assert.strictEqual(bksp(0), 0);

const oct = (display: number): number => parseInt(display.toString(8), 10);
assert.strictEqual(oct(123), 173);
assert.strictEqual(oct(173), 255);
assert.strictEqual(oct(0), 0);

const subst =
  (a: string, b: string) =>
  (display: number): number =>
    parseInt(display.toString().replaceAll(a, b), 10);
assert.strictEqual(subst("1", "8")(101), 808);
assert.strictEqual(subst("0", "8")(0), 8);
assert.strictEqual(subst("3", "8")(0), 0);

const div = (byString: string) => {
  const by = parseInt(byString, 10);
  return (display: number): number => Math.floor(display / by);
};
assert.strictEqual(div("7")(118), 16);
assert.strictEqual(div("7")(16), 2);
assert.strictEqual(div("7")(0), 0);

const times = (byString: string) => {
  const by = parseInt(byString, 10);
  return (display: number): number => display * by;
};
assert.strictEqual(times("11")(0), 0);
assert.strictEqual(times("11")(123), 1353);

const append =
  (a: string) =>
  (display: number): number =>
    display * 10 + parseInt(a, 10);
assert.strictEqual(append("3")(0), 3);
assert.strictEqual(append("3")(3), 33);
assert.strictEqual(append("4")(3), 34);

const resultFromSet = (set: Set<number>): number =>
  set.values().reduce((a, b) => a + b, 0);

function solve(buttonsString: string): [number, number] {
  const buttonLabels = [
    ...buttonsString.matchAll(/\[(.*?)\]/g).map(([_, m]) => m),
  ];

  const buttonFunctions = buttonLabels.map((label) => {
    if (label === "bksp") return bksp;
    if (label === "oct") return oct;
    {
      const arrowMatch = label.match(/(\d+)->(\d+)/);
      if (arrowMatch) return subst(arrowMatch[1], arrowMatch[2]);
    }
    {
      const slashMatch = label.match(/\/(\d+)/);
      if (slashMatch) return div(slashMatch[1]);
    }
    {
      const asteriskMatch = label.match(/\*(\d+)/);
      if (asteriskMatch) return times(asteriskMatch[1]);
    }
    {
      const numberMatch = label.match(/(\d+)/);
      if (numberMatch) return append(numberMatch[1]);
    }
    throw new Error(`Invalid button: "${label}"`);
  });

  const reachableIn3 = new Set<number>();
  for (const button1 of buttonFunctions) {
    for (const button2 of buttonFunctions) {
      for (const button3 of buttonFunctions) {
        const result = button3(button2(button1(0)));
        reachableIn3.add(result);
      }
    }
  }

  const stack = [0];
  const reachableAtMost4 = new Set<number>(stack);
  let start: number | undefined;
  while ((start = stack.pop()) !== undefined) {
    for (const button of buttonFunctions) {
      const result = button(start);
      if (result <= 9999 && !reachableAtMost4.has(result)) {
        reachableAtMost4.add(result);
        stack.push(result);
      }
    }
  }

  return [resultFromSet(reachableIn3), resultFromSet(reachableAtMost4)];
}

assert.deepStrictEqual(
  solve("[9] [*9] [/2] [1->9] [oct] [bksp]"),
  [4268, 35332647],
);

console.log(solve(input));
