// https://adventofcode.com/2019/day/11
// deno run --allow-read 11.ts INPUTFILE

import { IntCode } from "../intcode.ts";
import { Map2D } from "../../helpers/map2d.ts";

enum Direction {
  up,
  right,
  down,
  left,
}

enum PanelColor {
  black,
  white,
}
async function solve(program: string, panels = new Map2D<PanelColor>()) {
  let x = 0;
  let y = 0;
  let direction = Direction.up;
  function turnLeft() {
    direction = (direction + 3) % 4;
  }
  function turnRight() {
    direction = (direction + 1) % 4;
  }
  function moveForward() {
    switch (direction) {
      case Direction.up:
        y--;
        break;
      case Direction.right:
        x++;
        break;
      case Direction.down:
        y++;
        break;
      case Direction.left:
        x--;
        break;
    }
  }

  async function* camera() {
    while (true) {
      yield panels.get({ x, y }) ?? PanelColor.black;
    }
  }

  const interpreter = IntCode.from(program, camera());
  let mode = 0;

  for await (const output of interpreter.eachOutput()) {
    if (mode === 0) {
      panels.set({ x, y }, Number(output));
    } else {
      if (output === 0n) {
        turnLeft();
      } else {
        turnRight();
      }
      moveForward();
    }
    mode ^= 1;
  }

  return panels;
}

async function partOne(program: string) {
  return (await solve(program)).size.toString();
}

async function partTwo(program: string) {
  const panels = new Map2D<PanelColor>();
  panels.set({ x: 0, y: 0 }, PanelColor.white);
  await solve(program, panels);
  const [maxX, maxY, minX, minY] = panels.bounds;
  let result = ''
  for (let y = minY; y <= maxY; ++y) {
    for (let x = minX; x <= maxX; ++x) {
      result += panels.get({x, y}) ? "#" : "."
    }
    result += '\n'
  }
  return result
}

const input = Deno.readTextFileSync(Deno.args[0] ?? "input.txt");
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(await part(input));
  console.timeEnd(part.name);
}
