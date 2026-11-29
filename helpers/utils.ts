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
