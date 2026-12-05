import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input: string = (await readFile("input.txt", "utf8")).trim();

const bksp = (display: string): string => display.slice(0, -1);
assert.strictEqual(bksp("26"), "2");
assert.strictEqual(bksp("2"), "");
assert.strictEqual(bksp(""), "");

const oct = (display: string): string =>
  display && parseInt(display).toString(8);
assert.strictEqual(oct("123"), "173");
assert.strictEqual(oct("173"), "255");
assert.strictEqual(oct(""), "");

const subst =
  (a: string, b: string) =>
  (display: string): string => {
    if (!display && a === "0") return b;
    return display.replaceAll(a, b);
  };
assert.strictEqual(subst("1", "8")("101"), "808");
assert.strictEqual(subst("0", "8")(""), "8");
assert.strictEqual(subst("3", "8")(""), "");

const div = (byString: string) => {
  const by = parseInt(byString, 10);
  return (display: string): string => {
    const result = Math.floor(parseInt(display || "0", 10) / by).toFixed(0);
    if (result === "0") return "";
    return result;
  };
};
assert.strictEqual(div("7")("118"), "16");
assert.strictEqual(div("7")("16"), "2");
assert.strictEqual(div("7")(""), "");

const times = (byString: string) => {
  const by = parseInt(byString, 10);
  return (display: string): string =>
    display && Math.floor(parseInt(display, 10) * by).toFixed(0);
};
assert.strictEqual(times("11")(""), "");
assert.strictEqual(times("11")("123"), "1353");

const append =
  (a: string) =>
  (display: string): string =>
    display + a;
assert.strictEqual(append("3")(""), "3");
assert.strictEqual(append("3")("3"), "33");
assert.strictEqual(append("4")("3"), "34");

const resultFromSet = (set: Set<string>): number =>
  set
    .values()
    .map((v) => (v ? parseInt(v, 10) : 0))
    .reduce((a, b) => a + b, 0);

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

  const reachableIn3 = new Set<string>();
  for (const button1 of buttonFunctions) {
    for (const button2 of buttonFunctions) {
      for (const button3 of buttonFunctions) {
        const result = button3(button2(button1("")));
        reachableIn3.add(result);
      }
    }
  }

  const stack = [""];
  const reachableAtMost4 = new Set<string>(stack);
  let start: string | undefined;
  while ((start = stack.pop()) !== undefined) {
    for (const button of buttonFunctions) {
      const result = button(start);
      if (result.length <= 4 && !reachableAtMost4.has(result)) {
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
