import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";

const input: string = (await readFile("input.txt", "utf8")).trim();

const regex = /Seed: ([^\n]+)\nPassword start: (\d+)\nPassword length: (\d+)/;
const match = input.match(regex);

if (!match) throw new Error("Unparsable input");

const [_, seed, startString, lengthString] = match;
const start = parseInt(startString, 10);
const length = parseInt(lengthString, 10);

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

console.log(extended.substring(start - 1, start + length - 1));
