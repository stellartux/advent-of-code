interface EnumLike {
  [index: number | string]: string | number;
}

const opcodes: EnumLike = {
  [1]: "add",
  [2]: "mul",
  [3]: "input",
  [4]: "output",
  [5]: "jump-if-true",
  [6]: "jump-if-false",
  [7]: "less-than",
  [8]: "equals",
  [99]: "halt",
};

const parameterMode: EnumLike = {
  [0]: "position",
  [1]: "immediate",
};

for (const obj of [opcodes, parameterMode]) {
  for (const [key, val] of Object.entries(obj)) {
    obj[val] = key;
  }
}

function* defaultInput() {
  while (true) {
    const value = Number(prompt("Input a number"));
    if (!isNaN(value)) {
      yield value;
    }
  }
}

export class IntCode {
  memory;
  ip = 0;
  #program;
  #input;
  output: number[] = [];
  debug = false;

  constructor(
    program: number[],
    input: Iterator<number, void, void> = defaultInput(),
  ) {
    this.#program = program;
    this.memory = new Int32Array(program);
    this.#input = input;
  }

  get(i: number, mode = 1) {
    let result;
    if (mode === 0) {
      result = this.memory[this.memory[i]];
    } else if (mode === 1) {
      result = this.memory[i];
    } else {
      throw new Error("Unexpected parameter mode " + mode);
    }
    if (this.debug) {
      console.debug(`Get ${i} in mode ${mode} = ${result}`);
    }
    return result;
  }

  set(i: number, x: number, mode = 0) {
    if (mode === 0) {
      if (this.debug) {
        console.debug(`Setting ${i} (mode ${mode}) to ${x}`);
      }
      this.memory[this.memory[i]] = x;
    } else {
      throw new Error("Unexpected parameter mode " + mode);
    }
    return this;
  }

  run() {
    while (this.ip < this.memory.length) {
      this.step();
    }
  }

  step() {
    const [opcode, ...modes] = this.#params(this.memory[this.ip]);
    if (!this[opcode]) {
      console.warn(this.ip, ":", opcode, ...modes);
    }
    if (this.debug) {
      console.log("Executing", opcodes[opcode], "with modes", ...modes);
    }
    this[opcode](...modes);
  }

  reset() {
    this.memory.set(this.#program);
    this.ip = 0;
    this.output.length = 0
    return this;
  }

  #params(x: number) {
    return [
      x % 100,
      Math.floor(x / 100) % 10,
      Math.floor(x / 1000) % 10,
      Math.floor(x / 10000) % 10,
    ];
  }

  [opcodes.add](mode1: number, mode2: number, mode3: number) {
    const param1 = this.get(this.ip + 1, mode1);
    const param2 = this.get(this.ip + 2, mode2);
    const result = param1 + param2;
    if (this.debug) {
      console.debug(param1, "+", param2, "=", result);
    }
    this.set(this.ip + 3, result, mode3);
    this.ip += 4;
  }

  [opcodes.mul](mode1: number, mode2: number) {
    const param1 = this.get(this.ip + 1, mode1);
    const param2 = this.get(this.ip + 2, mode2);
    const result = param1 * param2;
    this.set(this.ip + 3, result);
    this.ip += 4;
  }

  [opcodes.input](mode: number) {
    const value = this.#input.next().value;
    if (value === undefined) {
      throw new Error("Unexpected end of input");
    }
    this.set(this.ip + 1, value, mode);
    this.ip += 2;
  }

  [opcodes.output](mode: number) {
    this.output.push(this.get(this.ip + 1, mode));
    this.ip += 2;
  }

  [opcodes["jump-if-true"]](mode1: number, mode2: number) {
    const param1 = this.get(this.ip + 1, mode1);
    if (param1 !== 0) {
      this.ip = this.get(this.ip + 2, mode2);
    } else {
      this.ip += 3;
    }
  }

  [opcodes["jump-if-false"]](mode1: number, mode2: number) {
    const param1 = this.get(this.ip + 1, mode1);
    if (param1 === 0) {
      this.ip = this.get(this.ip + 2, mode2);
    } else {
      this.ip += 3;
    }
  }

  [opcodes["less-than"]](mode1: number, mode2: number, mode3: number) {
    const param1 = this.get(this.ip + 1, mode1);
    const param2 = this.get(this.ip + 2, mode2);
    this.set(this.ip + 3, param1 < param2 ? 1 : 0, mode3);
    this.ip += 4;
  }

  [opcodes.equals](mode1: number, mode2: number, mode3: number) {
    const param1 = this.get(this.ip + 1, mode1);
    const param2 = this.get(this.ip + 2, mode2);
    this.set(this.ip + 3, param1 === param2 ? 1 : 0, mode3);
    this.ip += 4;
  }

  [opcodes.halt]() {
    this.ip = this.memory.length + 1;
  }

  static from(program: string, input?: Iterator<number, void, void>) {
    return new IntCode(program.trim().split(",").map(Number), input);
  }
}
