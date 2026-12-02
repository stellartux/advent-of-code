export interface Position {
  x: number;
  y: number;
}

export function* neighbours4({ x, y }: Position) {
  yield { x, y: y - 1 };
  yield { x: x - 1, y };
  yield { x: x + 1, y };
  yield { x, y: y + 1 };
}

export class Map2D<Value> implements Map<Position, Value> {
  #rows = new Map<number, Map<number, Value>>();

  constructor(grid?: Value[][]) {
    if (grid) {
      grid.forEach((row, y) =>
        row.forEach((value, x) => this.set({ x, y }, value))
      );
    }
  }

  get bounds(): [maxX: number, maxY: number, minX: number, minY: number] {
    let maxX = Number.MIN_SAFE_INTEGER, maxY = Number.MIN_SAFE_INTEGER;
    let minX = Number.MAX_SAFE_INTEGER, minY = Number.MAX_SAFE_INTEGER;
    for (const { x, y } of this.keys()) {
      if (x > maxX) maxX = x;
      if (x < minX) minX = x;
      if (y > maxY) maxY = y;
      if (y < minY) minY = y;
    }
    return [maxX, maxY, minX, minY];
  }

  // Map interface

  clear(): void {
    this.#rows.clear();
  }

  delete({ x, y }: Position): boolean {
    return Boolean(this.#rows.get(y)?.delete(x));
  }

  forEach(
    callbackfn: (
      value: Value,
      key: Position,
      map: Map<Position, Value>,
    ) => void,
    thisArg?: unknown,
  ): void {
    for (const [key, value] of this.entries()) {
      callbackfn.call(thisArg, value, key, this);
    }
  }

  get({ x, y }: Position) {
    return this.#rows.get(y)?.get(x);
  }

  has({ x, y }: Position) {
    return Boolean(this.#rows.get(y)?.has(x));
  }

  set({ x, y }: Position, value: Value) {
    this.#rows.getOrInsertComputed(y, () => new Map<number, Value>()).set(
      x,
      value,
    );
    return this;
  }

  get size() {
    return this.#rows.values().reduce((size, row) => size + row.size, 0);
  }

  *entries(): MapIterator<[Position, Value]> {
    for (const [y, row] of this.#rows.entries()) {
      for (const [x, val] of row.entries()) {
        yield [{ x, y }, val];
      }
    }
  }

  *keys(): MapIterator<Position> {
    for (const [y, row] of this.#rows.entries()) {
      for (const x of row.keys()) {
        yield { x, y };
      }
    }
  }

  *values(): MapIterator<Value> {
    for (const row of this.#rows.values()) {
      yield* row.values();
    }
  }

  getOrInsert({ x, y }: Position, defaultValue: Value): Value {
    const row = this.#rows.getOrInsertComputed(
      y,
      () => new Map<number, Value>(),
    );
    return row.getOrInsert(x, defaultValue);
  }

  getOrInsertComputed(
    position: Position,
    callback: (key: Position) => Value,
  ): Value {
    const { x, y } = position;
    const row = this.#rows.getOrInsertComputed(
      y,
      () => new Map<number, Value>(),
    );
    return row.getOrInsert(x, callback(position));
  }

  [Symbol.iterator](): MapIterator<[Position, Value]> {
    return this.entries();
  }

  get [Symbol.toStringTag]() {
    return "Map2D";
  }
}

export class Set2D implements ReadonlySetLike<Position> {
  #map;
  constructor() {
    this.#map = new Map2D<Position>();
  }
  [Symbol.iterator](): SetIterator<Position> {
    return this.keys();
  }
  forEach(callbackfn: (value: Position, value2: Position, set: Set2D) => void, thisArg?: unknown): void {
    for (const value of this.values()) {
      callbackfn.call(thisArg, value, value, this)
    }
  }
  get size() {
    return this.#map.size;
  }
  entries(): SetIterator<[Position, Position]> {
    return this.#map.entries();
  }
  keys(): SetIterator<Position> {
    return this.#map.keys();
  }
  values(): SetIterator<Position> {
    return this.#map.keys();
  }
  [Symbol.toStringTag]: string = "Set2D";
  has(position: Position) {
    return this.#map.has(position);
  }
  add(position: Position) {
    this.#map.set(position, position);
    return this;
  }
  clear() {
    this.#map.clear();
  }
  delete(position: Position) {
    return this.#map.delete(position);
  }
}

