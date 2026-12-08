import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input: string = (await readFile("input.txt", "utf8")).trim();

const regex = /Seed: ([^\n]+)\nPassword start: (\d+)\nPassword length: (\d+)/;
const match = input.match(regex);

if (!match) throw new Error("Unparsable input");

const [_, seed, startString, lengthString] = match;
const start = parseInt(startString, 10);
const length = parseInt(lengthString, 10);
const extra = 100000000000000;

// console.log({ seed, start, length });

let extended = seed;

for (let i = 0; extended.length < start + length; i++) {
  extended = `${extended}${extended
    .substring(i, i + i + 1)
    .split("")
    .reverse()
    .join("")}`;
  // console.log({ extended });
}

const at = (index: number): string => {
  let i = index;

  while (i >= seed.length) {
    const offset = i - seed.length;
    const l = Math.ceil((Math.sqrt(8 * (offset + 1) + 1) - 1) / 2);
    const reference = (l * (l - 1)) / 2;
    const k = offset - reference;
    const iNew = 2 * l - 2 - k;
    // console.log({ i, offset, l, reference, k, iNew });
    i = iNew;
  }
  return seed[i];
  console.log(`${seed[i]} vs ${extended[index]}`);
  return extended[index];
};

// for (let i = 7; i <= 18; i++) {
//   console.log(`### i=${i}`);
//   at(i);
// }

const atAll = (from: number, to: number): string => {
  let result = "";
  for (let i = from; i < to; i++) {
    result += at(i);
  }
  return result;
};

for (let i = 0; extended.length < start + length; i++) {
  assert.strictEqual(at(i), extended[i]);
}

let part1 = atAll(start - 1, start + length - 1);

assert.strictEqual(part1, extended.substring(start - 1, start + length - 1));

console.log(part1);

let part2 = atAll(extra + start - 1, extra + start + length - 1);

console.log(part2);
