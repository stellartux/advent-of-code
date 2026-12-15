// https://systemscheck.dev/missions/15

enum Plankton {
  ready,
  dormant,
  fading,
  active,
}

function load(filepath: string) {
  return new Torus(
    Deno.readTextFileSync(filepath)
      .trim()
      .matchAll(/\((\d+), (\d+)\)->(ready|active|fading|dormant)/g)
      .map(([_, phi, theta, plankton]) => ({
        phi: Number(phi),
        theta: Number(theta),
        //@ts-ignore _
        plankton: Plankton[plankton],
      })),
    filepath.startsWith("example") ? 36 : 360,
  );
}

interface AngularPoint {
  phi: number;
  theta: number;
}

class Torus {
  grid;
  #previous;
  #previous1;
  #previous2;
  #previous3;
  #size;
  constructor(
    points: Iterable<{ phi: number; theta: number; plankton: Plankton }>,
    size = 360,
  ) {
    this.grid = new Uint8Array(size * size);
    this.#previous = new Uint8Array(size * size);
    this.#previous1 = new Uint8Array(size * size);
    this.#previous2 = new Uint8Array(size * size);
    this.#previous3 = new Uint8Array(size * size);
    this.#size = size;
    for (const point of points) {
      this.set(point, point.plankton);
    }
  }

  get({ phi, theta }: AngularPoint) {
    return this.grid[this.#size * phi + theta];
  }

  getPrevious({ phi, theta }: AngularPoint) {
    return this.#previous[this.#size * phi + theta];
  }

  set({ phi, theta }: AngularPoint, plankton: Plankton) {
    this.grid[this.#size * phi + theta] = plankton;
  }

  *withinRangeOf({ phi, theta }: AngularPoint, maxOffset = 2) {
    for (let phiOffset = -maxOffset; phiOffset <= maxOffset; ++phiOffset) {
      for (
        let thetaOffset = -maxOffset;
        thetaOffset <= maxOffset;
        ++thetaOffset
      ) {
        if (phiOffset !== 0 || thetaOffset !== 0) {
          yield {
            phi: (phi + phiOffset + this.#size) % this.#size,
            theta: (theta + thetaOffset + this.#size) % this.#size,
          };
        }
      }
    }
  }

  *keys(): Generator<AngularPoint, void, void> {
    for (let phi = 0; phi < this.#size; ++phi) {
      for (let theta = 0; theta < this.#size; ++theta) {
        yield { phi, theta };
      }
    }
  }

  values(): ArrayIterator<Plankton> {
    return this.grid.values();
  }

  *entries(): Generator<[AngularPoint, Plankton], void, void> {
    for (const key of this.keys()) {
      yield [key, this.get(key)];
    }
  }

  step(n: number) {
    let skipped = false;
    for (let i = 0; i < n; ++i) {
      if (!skipped && this.grid.every((x, i) => x === this.#previous3[i])) {
        skipped = true;
        n = (n - i) % 4;
        i = -1;
        continue;
      }
      [
        this.grid,
        this.#previous,
        this.#previous1,
        this.#previous2,
        this.#previous3,
      ] = [
        this.#previous3,
        this.grid,
        this.#previous,
        this.#previous1,
        this.#previous2,
      ];
      nextHere: for (const here of this.keys()) {
        const plankton = this.getPrevious(here);
        if (plankton === Plankton.ready) {
          let count = 0;
          for (const there of this.withinRangeOf(here, 2)) {
            if (this.getPrevious(there) === Plankton.active && ++count >= 3) {
              this.set(here, Plankton.active);
              continue nextHere;
            }
          }
          this.set(here, Plankton.ready);
        } else {
          this.set(here, plankton - 1);
        }
      }
    }
  }

  show() {
    for (let phi = 0; phi < this.#size; ++phi) {
      let line = "";
      for (let theta = 0; theta < this.#size; ++theta) {
        line += [
          ".",
          "\x1b[34m;\x1b[0m",
          "\x1b[35mx\x1b[0m",
          "\x1b[31mX\x1b[0m",
        ][this.get({ phi, theta })];
      }
      console.log(line);
    }
  }

  display() {
    try {
      console.clear();
      console.log("\x1b[?1049h");
      setInterval(() => {
        console.log("\x1b[1;1H");
        this.show();
        this.step(1);
      }, 400);
    } finally {
      console.log("\x1b[?1049l");
    }
  }
}

function partOne(torus: Torus, n = 10) {
  torus.step(n);
  let result = 0;
  for (const plankton of torus.values()) {
    if (plankton === Plankton.active || plankton === Plankton.fading) {
      result += 1;
    }
  }
  return result;
}

function partTwo(torus: Torus) {
  return partOne(torus, 1_000_000_000 - 10)
}

const torus = load(Deno.args[Deno.args.length - 1]);
if (Deno.args[0] === "--display") {
  torus.display();
} else {
  for (const part of [partOne, partTwo]) {
    console.time(part.name);
    console.log(part(torus));
    console.timeEnd(part.name);
  }
}
