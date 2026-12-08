import { readFile } from "node:fs/promises";

const input: string = (await readFile("input.txt", "utf8")).trim();

const regex = /Seed: ([^\n]+)\nPassword start: (\d+)\nPassword length: (\d+)/;
const match = input.match(regex);

if (!match) throw new Error("Unparsable input");

const [_, seed, startString, lengthString] = match;
const start = parseInt(startString, 10);
const length = parseInt(lengthString, 10);

const at = (index: number): string => {
  while (index >= seed.length) {
    const offset = index - seed.length;
    const copyLength = Math.ceil((Math.sqrt(8 * (offset + 1) + 1) - 1) / 2);
    const baseOffset = (copyLength * (copyLength - 1)) / 2;
    const indexInCopy = offset - baseOffset;
    const copyEnd = 2 * copyLength - 2;
    index = copyEnd - indexInCopy;
  }

  return seed[index];
};

const atAll = (from: number, to: number): string => {
  let result = "";
  for (let i = from; i < to; i++) {
    result += at(i);
  }
  return result;
};

for (const extra of [0, 100000000000000]) {
  console.log(atAll(extra + start - 1, extra + start + length - 1));
}
