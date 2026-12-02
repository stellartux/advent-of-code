// https://adventofcode.com/2019/day/25
// deno run --allow-read 25.ts INPUTFILE

import { ascii, IntCode } from "../intcode.ts";

const program = Deno.readTextFileSync("./input.txt");

// const commands: string[] = [];

/*
                   |------------------------|
Map :              | Warp Drive Maintenance |
                   |----------------------------------------------------------------------------------------|
                   |  Arcade  | Hot Chocolate Fountain | Sick Bay | Gift Wrapping Cente   | Navigation      |
                   |          | wreath                 |~photons~ |                       | weather machine |
                   |----------------------------------------------------------------------------------------|
                              | Hull Breach         | Observatory | Storage         |
                              |                     | Food ration | ~infinite loop~ |
---------------------------------------------------------------------------------------------------------------|
| Stables      | Holodeck     | Hallway             | Science Lab | Corridor       || Security Checkpoint      |
| astrolabe    | prime number |~giant electromagnet~|~molten lava~|~escape pod~    ||                          |
---------------------------------------------------------------------------------------------------------------|
                              | Passages            |             | Engineering     | Crew Quarters            |
                              | candy cane          |             | hypercube       | space law space brochure |
                              |---------------------|             |--------------------------------------------|
*/
async function* input() {
  yield* ascii(
    "south",
    "west",
    "take prime number",
    "west",
    "take astrolabe",
    "east",
    "east",
    "south",
    "take candy cane",
    "north",
    "north",
    "north",
    "take wreath",
    "east",
    "east",
    "east",
    "take weather machine",
    "west",
    "west",
    "west",
    "south",
    "east",
    "take food ration",
    "south",
    "east",
    "south",
    "take hypercube",
    "east",
    "take space law space brochure",
    "north",
  );

  const items = [
    "prime number",
    "astrolabe",
    "candy cane",
    "wreath",
    "weather machine",
    "food ration",
    "hypercube",
    "space law space brochure",
  ];

  const inventory = new Set(items);

  for (let itemSet = 0; itemSet < 2 ** items.length; ++itemSet) {
    for (const [key, item] of items.entries()) {
      if (itemSet & (1 << key)) {
        if (!inventory.has(item)) {
          inventory.add(item);
          yield* ascii("take " + item);
        }
      } else if (inventory.has(item)) {
        inventory.delete(item);
        yield* ascii("drop " + item);
      }
    }
    yield* ascii("west")
  }

  while (true) {
    const command = prompt("");
    if (!command) break;
    // commands.push(command);
    yield* ascii(command);
  }
}

try {
  const interpreter = IntCode.from(program, input());
  const line: number[] = [];
  for await (const output of interpreter.eachOutput()) {
    if (output === 10n) {
      console.log(String.fromCharCode(...line));
      line.length = 0;
    } else {
      line.push(Number(output));
    }
  }
} finally {
  // console.log(commands);
}
