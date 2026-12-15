// https://systemscheck.dev/missions/13

function load(filepath: string) {
  return Deno.readTextFileSync(filepath)
    .trim()
    .split(":")
    .map((str) => {
      const [x, y] = str.split(",", 2);
      return { x: Number(x), y: Number(y) };
    });
}

type Input = ReturnType<typeof load>;

interface Point {
  x: number;
  y: number;
}

class Grid {
  #minX;
  #maxX;
  #minY;
  #maxY;
  #cells;
  width;
  constructor(points: Point[]) {
    this.#minX = Math.min(...points.map(({ x }) => x));
    this.#maxX = Math.max(...points.map(({ x }) => x));
    this.#minY = Math.min(...points.map(({ y }) => y));
    this.#maxY = Math.max(...points.map(({ y }) => y));
    this.width = this.#maxX - this.#minX;
    const height = this.#maxY - this.#minY;
    this.#cells = new Uint8Array(this.width * height);
    for (const point of points) {
      this.add(point);
    }
  }

  #inbounds({ x, y }: Point) {
    return x >= this.#minX && x <= this.#maxX &&
      y >= this.#minY && y <= this.#maxY;
  }

  #offset({ x, y }: Point) {
    return (y - this.#minY) * this.width + (x - this.#minX);
  }

  add(point: Point) {
    if (this.#inbounds(point)) {
      this.#cells[this.#offset(point)] = 1;
    }
  }

  delete(point: Point) {
    if (this.#inbounds(point)) {
      this.#cells[this.#offset(point)] = 0;
    }
  }

  has(point: Point) {
    return this.#inbounds(point) && this.#cells[this.#offset(point)] === 1;
  }

  *points() {
    for (let y = this.#minY; y <= this.#maxY; ++y) {
      for (let x = this.#minX; x <= this.#maxX; ++x) {
        yield { x, y };
      }
    }
  }

  floodfill(point: Point) {
    if (this.has(point)) {
      let queue = [point];
      while (queue[0]) {
        const newQueue: typeof queue = [];
        for (const here of queue) {
          if (this.has(here)) {
            this.delete(here);
            newQueue.push(...this.neighbours8(here));
          }
        }
        queue = newQueue;
      }
      return true;
    }
    return false;
  }

  *neighbours8({ x, y }: Point): Generator<Point> {
    if (y > this.#minY) {
      if (x > this.#minX) {
        yield { x: x - 1, y: y - 1 };
      }
      yield { x, y: y - 1 };
      if (x < this.#maxX) {
        yield { x: x + 1, y: y - 1 };
      }
    }
    if (x > this.#minX) {
      yield { x: x - 1, y };
    }
    if (x < this.#maxX) {
      yield { x: x + 1, y };
    }
    if (y < this.#maxY) {
      if (x > this.#minX) {
        yield { x: x - 1, y: y + 1 };
      }
      yield { x, y: y + 1 };
      if (x < this.#maxX) {
        yield { x: x + 1, y: y + 1 };
      }
    }
  }

  *neighbours4({ x, y }: Point): Generator<Point> {
    yield { x, y: y - 1 };
    yield { x: x - 1, y };
    yield { x: x + 1, y };
    yield { x, y: y + 1 };
  }

  totalCoastline() {
    let result = 0;
    for (const point of this.points()) {
      if (this.has(point)) {
        for (const neighbour of this.neighbours4(point)) {
          if (!this.has(neighbour)) {
            ++result;
          }
        }
      }
    }
    return result;
  }

  toString() {
    let result = "";
    for (let y = this.#minY; y <= this.#maxY; ++y) {
      for (let x = this.#minX; x <= this.#maxX; ++x) {
        result += this.has({ x, y }) ? "#" : ".";
      }
      result += "\n";
    }
    return result;
  }
}

function partOne(points: Input) {
  let result = 0;
  const grid = new Grid(points);
  for (const point of grid.points()) {
    if (grid.floodfill(point)) {
      ++result;
    }
  }
  return result;
}

function partTwo(points: Input) {
  return new Grid(points).totalCoastline();
}

const input = load(Deno.args[0]);
for (const part of [partOne, partTwo]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
