const opcodes = {
  [1]: "add",
  [2]: "mul",
  [99]: "halt",
  add: 1,
  mul: 2,
  halt: 99,
};

export class IntCode {
  memory;
  #ip = 0;
  #program

  constructor(program: number[]) {
    this.#program = program
    this.memory = new Uint32Array(program);
  }

  get(i: number) {
    return this.memory[i];
  }

  set(i: number, x: number) {
    this.memory[i] = x;
    return this;
  }

  run() {
    while (this.#ip < this.memory.length) {
      this[this.get(this.#ip)]();
    }
  }

  reset() {
    this.memory.set(this.#program)
    this.#ip = 0
    return this
  }

  [opcode: number]: () => void;

  [opcodes.add]() {
    this.set(
      this.get(this.#ip + 3),
      this.get(this.get(this.#ip + 1)) + this.get(this.get(this.#ip + 2)),
    );
    this.#ip += 4;
  }

  [opcodes.mul]() {
    this.set(
      this.get(this.#ip + 3),
      this.get(this.get(this.#ip + 1)) * this.get(this.get(this.#ip + 2)),
    );
    this.#ip += 4;
  }

  [opcodes.halt]() {
    this.#ip = this.memory.length;
  }

  static from(input: string) {
    return new IntCode(input.trim().split(/\D+/g).map(Number));
  }
}
