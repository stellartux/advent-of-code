// https://adventofcode.com/2026/day/7
// deno run --allow-read 7.ts INPUTFILE

import { Position } from "../../helpers/map2d.ts";

type Rule = {
  type: "from";
  here: string;
  there: string;
  x: number;
  y: number;
} | {
  type: "between";
  here: string;
  there: string;
  there2: string;
};

class Ruleset {
  vars: Map<string, Position>;
  rules: Map<string, Rule[]>;
  names: Set<string>;

  constructor(rules: Iterable<string>) {
    this.vars = new Map();
    this.rules = new Map();
    this.names = new Set();
    for (const rule of rules) {
      let groups;
      if (
        (groups = rule.match(/(?<here>\S+) is at (?<x>\d+),(?<y>\d+)/)
          ?.groups)
      ) {
        const { here, x, y } = groups;
        this.names.add(here);
        this.vars.set(here, { x: Number(x), y: Number(y) });
      } else if (
        (groups = rule.match(
          /(?<here>\S+) is (?<x>[-+]?\d+),(?<y>[-+]?\d+) from (?<there>\S+)/,
        )?.groups)
      ) {
        const { here, x, y, there } = groups;
        this.names.add(here);
        this.names.add(there);
        this.rules.getOrInsert(here, []).push({
          type: "from",
          here,
          there,
          x: Number(x),
          y: Number(y),
        });
      } else if (
        (groups = rule.match(
          /(?<here>\S+) is (?<type>between) (?<there>\S+) and (?<there2>\S+)/,
        )?.groups)
      ) {
        const { here, there, there2 } = groups;
        this.names.add(here);
        this.names.add(there);
        this.names.add(there2);
        this.rules.getOrInsert(here, []).push(groups as Rule);
      } else {
        throw new Error(`Could not parse "${rule}".`);
      }
    }
  }

  get(name: string) {
    if (!this.names.has(name)) throw new Error("No key matching " + name);
    if (!this.vars.has(name)) {
      for (const rule of this.rules.get(name) as Rule[]) {
        if (rule.type === "from") {
          const there = this.get(rule.there);
          if (there) {
            this.vars.set(name, { x: there.x + rule.x, y: there.y + rule.y });
            break;
          }
        } else if (rule.type === "between") {
          const there = this.get(rule.there);
          const there2 = this.get(rule.there2);
          if (there && there2) {
            this.vars.set(name, {
              x: Math.min(there.x, there2.x) + Math.abs(there.x - there2.x) / 2,
              y: Math.min(there.y, there2.y) + Math.abs(there.y - there2.y) / 2,
            });
            break;
          }
        }
      }
    }
    return this.vars.get(name);
  }
}

function load(path: string) {
  return new Ruleset(
    Deno.readTextFileSync(path)
      .trim()
      .split(/\r?\n/),
  );
  // .map((line) => {
  //   let match = line.match(/(\S+) is at ([-+]?\d+),([-+]\d+)/);
  //   if (match) {
  //     const [_, name, x, y] = match
  //     return { }
  //   }
  // });
}

type Input = ReturnType<typeof load>;

function partOne(input: Input) {
  const position = input.get("SHOVEL")
  if (position) {
    return position.x + ',' + position.y
  }
}

// function partTwo(input: Input) {
// }

const input = load(Deno.args[0]);
for (const part of [partOne]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
