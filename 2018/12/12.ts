// https://adventofcode.com/2018/day/12
// deno run --allow-read 12.ts INPUTFILE

class Plants implements ReadonlySetLike<number> {
  #state = new Set<number>();
  #size = 0;
  #min?: number;
  #max?: number;
  #rules;
  history: string[] = [];

  constructor(rules: Set<number>, numbers: Iterable<number>) {
    this.#rules = rules;
    this.#state = new Set(numbers);
    this.#min = Math.min(...this.#state);
    this.#max = Math.max(...this.#state);
  }

  static from(str: string) {
    const [initialLine, _, ...lines] = str.trim().split(/\r?\n/);
    const values = new Set<number>();
    const initialState = initialLine.match(/initial state: ([.#]*)/)
      ?.[1] as string;
    for (let i = 0; i < initialState.length; ++i) {
      if (initialState[i] === "#") {
        values.add(i);
      }
    }
    const rules = new Set<number>();
    for (const line of lines) {
      const [left, right] = line.split(" => ", 2);
      if (right === "#") {
        let key = 0;
        for (let i = 0; i < left.length; ++i) {
          key = key * 2 + Number(left[i] === "#");
        }
        rules.add(key);
      }
    }
    return new Plants(rules, values);
  }

  add(plant: number) {
    if (!this.#state.has(plant)) {
      this.#state.add(plant);
      if (this.#min === undefined || plant < this.#min) {
        this.#min = plant;
      }
      if (this.#max === undefined || plant > this.#max) {
        this.#max = plant;
      }
    }
    return this;
  }

  keys(): Iterator<number, void, void> {
    return this.#state.keys();
  }

  *keyRange() {
    for (let i = this.#min ?? 0; i <= (this.#max ?? 0); ++i) {
      yield i;
    }
  }

  has(value: number): boolean {
    return this.#state.has(value);
  }

  ruleId(index: number) {
    let ruleId = 0;
    for (let i = index - 2; i <= index + 2; ++i) {
      ruleId = 2 * ruleId + Number(this.has(i));
    }
    return ruleId;
  }

  get size(): number {
    return this.#size;
  }

  toString() {
    let result = "..";
    for (const i of this.keyRange()) {
      if (i === 0) {
        result += "\x1b[33m" + (this.has(i) ? "#" : ".") + "\x1b[0m";
      } else {
        result += this.has(i) ? "#" : ".";
      }
    }
    return result + "..";
  }

  [Symbol.iterator]() {
    return this.#state.values();
  }

  step(n = 1) {
    if (this.history.length === 0) {
      this.history.push(this.toString());
    }
    for (let i = 1; i <= n; ++i) {
      const result = new Set<number>();
      for (
        let index = (this.#min ?? 0) - 2;
        index <= (this.#max ?? 0) + 2;
        index++
      ) {
        if (this.#rules.has(this.ruleId(index))) {
          result.add(index);
          if (this.#min !== undefined && index < this.#min) {
            this.#min = index;
          }
          if (this.#max !== undefined && index > this.#max) {
            this.#max = index;
          }
        }
      }
      this.history.push(this.toString());
      this.#state = result;
    }
    return this;
  }

  copy() {
    return new Plants(new Set(this.#rules), new Set(this.#state));
  }

  show() {
    for (const [i, l] of this.history.entries()) {
      console.log(i.toString().padStart(2, " ") + ":", l.toString());
    }
    return this;
  }

  sumAllPots() {
    let result = 0;
    for (const id of this.#state) {
      result += id;
    }
    return result;
  }
}

function load(path: string) {
  return Plants.from(Deno.readTextFileSync(path));
}

function partOne(plants: Plants) {
  return plants.step(20).sumAllPots();
}

const input = load(Deno.args[0]);
for (const part of [partOne]) {
  console.time(part.name);
  console.log(part(input));
  console.timeEnd(part.name);
}
