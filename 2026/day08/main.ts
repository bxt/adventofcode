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

const at = (i: number): string => {
  return extended[i];
};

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
