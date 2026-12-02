export function* groupsOf<T>(n: number, iterable: Iterable<T>): Generator<T[]> {
  const iterator = iterable[Symbol.iterator]();
  let value: T, done: boolean | undefined = false;
  while (!done) {
    const result: T[] = [];
    for (let i = 0; i < n; ++i) {
      ({ value, done } = iterator.next());
      if (done) {
        if (result.length > 0) {
          yield result;
        }
        return;
      } else {
        result.push(value);
      }
    }
    yield result;
  }
}

export async function* asyncGroupsOf<T>(n: number, iterable: AsyncIterable<T>): AsyncGenerator<T[]> {
  const iterator = iterable[Symbol.asyncIterator]();
  let value: T, done: boolean | undefined = false;
  while (!done) {
    const result: T[] = [];
    for (let i = 0; i < n; ++i) {
      ({ value, done } = await iterator.next());
      if (done) {
        if (result.length > 0) {
          yield result;
        }
        return;
      } else {
        result.push(value);
      }
    }
    yield result;
  }
}

export function countmap<T>(iterable: Iterable<T>) {
  const result = new Map<T, number>();
  for (const value of iterable) {
    result.set(value, result.getOrInsert(value, 0) + 1);
  }
  return result;
}

export function countrecord<T extends (string | number | symbol)>(
  iterable: Iterable<T>,
) {
  const result: Record<T, number> = {} as Record<T, number>;
  for (const value of iterable) {
    result[value] ??= 0;
    result[value]++;
  }
  return result;
}

export function clumped<T>(iterable: Iterable<T>) {
  const result: { value: T; count: number }[] = [];
  const iterator = iterable[Symbol.iterator]();
  let { value, done } = iterator.next();
  if (done) {
    return result;
  }
  let nextValue;
  let count = 1;
  while (({ value: nextValue, done } = iterator.next())) {
    if (done) break;
    if (nextValue === value) {
      count++;
    } else {
      result.push({ value, count });
      value = nextValue;
      count = 1;
    }
  }
  return result;
}
