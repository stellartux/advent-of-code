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
  [9]: "relative-base-offset",
  [99]: "halt",
};

const parameterMode: EnumLike = {
  [0]: "position",
  [1]: "immediate",
  [2]: "relative",
};

for (const obj of [opcodes, parameterMode]) {
  for (const [key, val] of Object.entries(obj)) {
    obj[val] = key;
  }
}

async function* defaultInput() {
  while (true) {
    const value = Number(prompt("Input a number"));
    if (!isNaN(value)) {
      yield value;
    } else {
      break;
    }
  }
}

export class IntCode {
  memory: bigint[];
  ip = 0;
  #program;
  #input;
  #rbo = 0n;
  output: bigint[] = [];
  debug = false;

  constructor(
    program: number[],
    input: AsyncIterator<number | bigint, void, void> = defaultInput(),
  ) {
    this.#program = program;
    this.memory = program.map(BigInt);
    this.#input = input;
  }

  #get(i: number | bigint) {
    if (i < this.memory.length) {
      return (this.memory[Number(i)] ??= 0n);
    } else {
      return 0n;
    }
  }

  get(i: number, mode = 1) {
    let result: bigint;
    if (mode === 0) {
      result = this.#get(this.#get(i));
    } else if (mode === 1) {
      result = this.#get(i);
    } else if (mode === 2) {
      result = this.#get(this.#get(i) + this.#rbo);
    } else {
      throw new Error(
        "Unexpected parameter mode " + mode + " (" + typeof mode + ")",
      );
    }
    if (this.debug) {
      console.debug(`Get ${i} in mode ${mode} = ${result}`);
    }
    return result;
  }

  set(i: number, x: bigint | number, mode = 0) {
    if (this.debug) {
      console.debug(`Setting ${i} (mode ${mode}) to ${x}`);
    }
    if (mode === 0) {
      this.memory[Number(this.memory[i])] = BigInt(x);
    } else if (mode === 2) {
      this.memory[Number(this.memory[i] + this.#rbo)] = BigInt(x);
    } else {
      throw new Error(
        "Unexpected parameter mode " + mode + " (" + typeof mode + ")",
      );
    }
    return this;
  }

  async run() {
    while (this.ip < this.memory.length) {
      await this.step();
    }
  }

  async *eachOutput() {
    while (true) {
      this.output.length = 0;
      while (this.ip < this.memory.length && this.output.length === 0) {
        await this.step();
      }
      if (this.output.length === 0) {
        break;
      }
      yield* this.output;
    }
  }

  async step() {
    const [opcode, ...modes] = this.#params(this.get(this.ip));
    if (!this[opcode]) {
      console.warn(this.ip, ":", opcode, ...modes);
    }
    if (this.debug) {
      console.log("Executing", opcodes[opcode], "with modes", ...modes);
    }
    await this[opcode](...modes);
  }

  reset() {
    this.memory = this.#program.map(BigInt);
    this.ip = 0;
    this.output.length = 0;
    return this;
  }

  #params(x: bigint) {
    return [
      x % 100n,
      (x / 100n) % 10n,
      (x / 1000n) % 10n,
      (x / 10000n) % 10n,
    ].map(Number);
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

  [opcodes.mul](mode1: number, mode2: number, mode3: number) {
    const param1 = this.get(this.ip + 1, mode1);
    const param2 = this.get(this.ip + 2, mode2);
    const result = param1 * param2;
    this.set(this.ip + 3, result, mode3);
    this.ip += 4;
  }

  async [opcodes.input](mode: number) {
    const value = (await this.#input.next()).value;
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
    if (param1 !== 0n) {
      this.ip = Number(this.get(this.ip + 2, mode2));
    } else {
      this.ip += 3;
    }
  }

  [opcodes["jump-if-false"]](mode1: number, mode2: number) {
    const param1 = this.get(this.ip + 1, mode1);
    if (param1 === 0n) {
      this.ip = Number(this.get(this.ip + 2, mode2));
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

  [opcodes["relative-base-offset"]](mode: number) {
    this.#rbo += this.get(this.ip + 1, mode);
    this.ip += 2;
  }

  [opcodes.halt]() {
    this.ip = this.memory.length + 1;
  }

  static from(program: string, input?: AsyncIterator<number, void, void>) {
    return new IntCode(program.trim().split(",").map(Number), input);
  }
}

export async function* ascii(...strs: string[]) {
  for (const str of strs) {
    for (let i = 0; i < str.length; ++i) {
      yield str.charCodeAt(i);
    }
    yield 10;
  }
}
