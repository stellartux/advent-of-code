// https://adventofcode.com/2019/day/17

import { IntCode } from "../intcode.ts";
import { groupsOf } from "../../helpers/utils.ts";

function loadGrid(program: string) {
  const interpreter = IntCode.from(program);
  interpreter.run();

  const grid: string[][] = [[]];

  for (const tile of interpreter.output) {
    if (tile === 10n) {
      grid.push([]);
    } else {
      grid.at(-1)?.push(String.fromCharCode(Number(tile)));
    }
  }
  while (grid.at(-1)?.length === 0) grid.pop();
  return grid;
}

function partOne(grid: string[][]) {
  let result = 0;
  for (const [y, row] of grid.entries()) {
    for (const [x, tile] of row.entries()) {
      if (
        tile === "#" &&
        grid[y - 1]?.[x] === "#" &&
        grid[y + 1]?.[x] === "#" &&
        grid[y][x - 1] === "#" &&
        grid[y][x + 1] === "#"
      ) {
        result += x * y;
      }
    }
  }
  return result;
}

const program = Deno.readTextFileSync(Deno.args[0]);
const grid = loadGrid(program);
console.log(partOne(grid));
// console.log(grid.map((row) => row.join("")).join("\n"));

enum Direction {
  up,
  right,
  down,
  left,
}

function explorePath(grid: string[][]) {
  let direction = Direction.up;
  let y = grid.findIndex((s) => s.includes("^"));
  let x = grid[y].indexOf("^");
  const path: string[] = [];
  function turnLeft() {
    path.push("L");
    switch (direction) {
      case Direction.up:
        direction = Direction.left;
        break;
      case Direction.right:
        direction = Direction.up;
        break;
      case Direction.down:
        direction = Direction.right;
        break;
      case Direction.left:
        direction = Direction.down;
        break;
    }
  }
  function turnRight() {
    path.push("R");
    switch (direction) {
      case Direction.up:
        direction = Direction.right;
        break;
      case Direction.right:
        direction = Direction.down;
        break;
      case Direction.down:
        direction = Direction.left;
        break;
      case Direction.left:
        direction = Direction.up;
        break;
    }
  }
  function moveForward() {
    let moves = 0;
    while (canMoveForward()) {
      moves++;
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
    path.push(moves.toString());
  }
  function canTurnLeft() {
    switch (direction) {
      case Direction.up:
        return grid[y][x - 1] === "#";
      case Direction.right:
        return grid[y - 1]?.[x] === "#";
      case Direction.down:
        return grid[y][x + 1] === "#";
      case Direction.left:
        return grid[y + 1]?.[x] === "#";
    }
  }
  function canTurnRight() {
    switch (direction) {
      case Direction.up:
        return grid[y][x + 1] === "#";
      case Direction.right:
        return grid[y + 1]?.[x] === "#";
      case Direction.down:
        return grid[y][x - 1] === "#";
      case Direction.left:
        return grid[y - 1]?.[x] === "#";
    }
  }
  function canMoveForward() {
    switch (direction) {
      case Direction.up:
        return grid[y - 1]?.[x] === "#";
      case Direction.right:
        return grid[y][x + 1] === "#";
      case Direction.down:
        return grid[y + 1]?.[x] === "#";
      case Direction.left:
        return grid[y][x - 1] === "#";
    }
  }

  while (true) {
    if (canTurnRight()) {
      turnRight();
    } else if (canTurnLeft()) {
      turnLeft();
    } else {
      break;
    }
    moveForward();
  }

  return path;
}

const path = explorePath(grid);

console.log(path.join());

function pathToGraph(path: string[], n = 2) {
  const graph: Record<string, Record<string, number>> = {};
  const tags = [...groupsOf(n, path).map((group) => group.join())];
  for (let i = 0; i < tags.length - 1; i++) {
    graph[tags[i]] ??= {};
    graph[tags[i]][tags[i + 1]] ??= 0;
    graph[tags[i]][tags[i + 1]]++;
  }
  return graph;
}

// for (let i = 1; i < 7; i++) {
//   console.log(pathToGraph(path, i));
// }

function* ascii(str: string | null) {
  if (str) {
    for (let i = 0; i < str.length; ++i) {
      yield str.charCodeAt(i);
    }
    yield 10;
  }
}

function partTwo() {
  function* input() {
    yield* ascii("A,B,A,C,A,B,C,B,C,B");
    yield* ascii("R,8,L,10,L,12,R,4");
    yield* ascii("R,8,L,12,R,4,R,4");
    yield* ascii("R,8,L,10,R,8");
    yield* ascii("n");
  }
  const interpreter = IntCode.from(program, input());
  interpreter.memory[0] = 2n;
  try {
    interpreter.run();
  } catch (e) {
    console.log(String.fromCharCode(...interpreter.output.map(Number)));
    throw e;
  }
  return interpreter.output;
}

const result = partTwo();

console.log(result.filter((x) => x > 128)[0].toString())
