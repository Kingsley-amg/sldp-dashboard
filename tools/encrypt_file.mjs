// Encrypts a file (the cleaned-data zip) for the password-locked dashboard page.
//
//   DATA_PASSWORD=... node tools/encrypt_file.mjs <in.zip> <out.enc.json> <download-name.zip>
//
// Same scheme as tools/encrypt_queue.mjs (PBKDF2-SHA256, 310,000 iterations, AES-256-GCM),
// so the page decrypts it in the browser with Web Crypto. The file is not compressed again
// (a zip already is). Without DATA_PASSWORD only a placeholder is published.
import { readFileSync, writeFileSync, mkdirSync, existsSync } from "node:fs";
import { dirname } from "node:path";
import { randomBytes, pbkdf2Sync, createCipheriv } from "node:crypto";

const [src, dest, name] = process.argv.slice(2);
if (!src || !dest) { console.error("usage: node tools/encrypt_file.mjs <in> <out.enc.json> [download name]"); process.exit(2); }
const password = process.env.DATA_PASSWORD || "";
mkdirSync(dirname(dest), { recursive: true });
if (!password || !existsSync(src)) {
  writeFileSync(dest, JSON.stringify({ v: 1, available: false,
    note: !password ? "The cleaned dataset is not published because the DATA_PASSWORD secret is not set in the repository." : "The cleaned dataset could not be built at the last update." }));
  console.log(!password ? "DATA_PASSWORD not set: placeholder written." : `${src} missing: placeholder written.`);
  process.exit(0);
}
if (password.length < 10) { console.error("DATA_PASSWORD must be at least 10 characters."); process.exit(1); }
const ITER = 310000, salt = randomBytes(16), iv = randomBytes(12);
const key = pbkdf2Sync(password, salt, ITER, 32, "sha256");
const c = createCipheriv("aes-256-gcm", key, iv);
const ct = Buffer.concat([c.update(readFileSync(src)), c.final(), c.getAuthTag()]);
writeFileSync(dest, JSON.stringify({ v: 1, available: true, kdf: "PBKDF2-SHA256", iter: ITER, cipher: "AES-256-GCM", gzip: false,
  name: name || "data.zip", made: new Date().toISOString(), salt: salt.toString("base64"), iv: iv.toString("base64"), data: ct.toString("base64") }));
console.log(`Encrypted ${src} -> ${dest} (${(ct.length / 1024).toFixed(1)} KB).`);
