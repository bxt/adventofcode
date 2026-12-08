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

const at = (index: number): string => {
  let i = index;

  while (i >= seed.length) {
    const offset = i - seed.length;
    const copyLength = Math.ceil((Math.sqrt(8 * (offset + 1) + 1) - 1) / 2);
    const baseOffset = (copyLength * (copyLength - 1)) / 2;
    const indexInCopy = offset - baseOffset;
    const copyEnd = 2 * copyLength - 2;
    i = copyEnd - indexInCopy;
  }

  return seed[i];
};

const atAll = (from: number, to: number): string => {
  let result = "";
  for (let i = from; i < to; i++) {
    result += at(i);
  }
  return result;
};

let part1 = atAll(start - 1, start + length - 1);

console.log(part1);

let part2 = atAll(extra + start - 1, extra + start + length - 1);

console.log(part2);
