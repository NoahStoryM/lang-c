import { readFileSync, writeFileSync } from 'node:fs';
import assert from 'node:assert/strict';

const [modulePath, ...args] = process.argv.slice(2);
const input = readFileSync(0);
const { instance } = await WebAssembly.instantiate(readFileSync(modulePath));
const { memory, run } = instance.exports;
const page = new Uint8Array(memory.buffer);
assert.equal(page.length, 65536);
assert.equal(args.length + 1, run.length);
page.fill(0xa5);
page.set(input);

try {
  run(input.length, ...args.map(Number));
} catch (e) {
  if (!(e instanceof WebAssembly.RuntimeError) || !/unreachable/i.test(e.message)) throw e;
  process.exitCode = 1;
}
assert.ok(page.subarray(input.length).every(b => b === 0xa5), 'outside logical memory');
writeFileSync(1, page.subarray(0, input.length));
