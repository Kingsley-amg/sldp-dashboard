// Decrypts the published patient queue (docs/data/queue.enc.json) inside a GitHub job, so the
// weekly district reports can list Patient IDs and due dates. The plain file is written to the
// runner's temporary folder only and is never committed or published.
//
//   QUEUE_PASSWORD=... node tools/decrypt_queue.mjs <queue.enc.json> <queue.json>
import { readFileSync, writeFileSync } from "node:fs";
import { pbkdf2Sync, createDecipheriv } from "node:crypto";
import { gunzipSync } from "node:zlib";

const [src, dest] = process.argv.slice(2);
if (!src || !dest) { console.error("usage: node tools/decrypt_queue.mjs <queue.enc.json> <queue.json>"); process.exit(2); }
const E = JSON.parse(readFileSync(src, "utf8"));
const password = process.env.QUEUE_PASSWORD || "";
if (!E.available || !password) {
  writeFileSync(dest, JSON.stringify({ rows: [] }));
  console.warn("No encrypted queue or no QUEUE_PASSWORD: the district reports will have an empty follow-up list.");
  process.exit(0);
}
const key = pbkdf2Sync(password, Buffer.from(E.salt, "base64"), E.iter, 32, "sha256");
const buf = Buffer.from(E.data, "base64");
const d = createDecipheriv("aes-256-gcm", key, Buffer.from(E.iv, "base64"));
d.setAuthTag(buf.subarray(buf.length - 16));
let plain = Buffer.concat([d.update(buf.subarray(0, buf.length - 16)), d.final()]);
if (E.gzip) plain = gunzipSync(plain);
writeFileSync(dest, plain);
console.log(`Queue decrypted: ${JSON.parse(plain).rows?.length ?? 0} rows.`);
