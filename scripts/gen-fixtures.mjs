import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import qrcode from "qrcode-generator";

const referenceSource = fs.readFileSync(
  new URL("../node_modules/qrcode-generator/dist/qrcode.mjs", import.meta.url),
  "utf8",
);
const elmTables = fs.readFileSync(new URL("../src/Qrkr/Tables.elm", import.meta.url), "utf8");

function referenceTable(name) {
  const match = referenceSource.match(new RegExp(`const ${name} = (\\[[\\s\\S]*?\\n  \\]);`));
  assert.ok(match, `Could not locate ${name} in qrcode-generator`);
  return Function(`"use strict"; return (${match[1]})`)();
}

function elmTable(beginMarker, endMarker) {
  const section = elmTables.split(beginMarker)[1]?.split(endMarker)[0];
  assert.ok(section, `Could not locate ${beginMarker} in Tables.elm`);
  return [...section.matchAll(/\[([\d\s,]*)\]/g)].map((match) =>
    match[1].trim() === "" ? [] : match[1].split(",").map((value) => Number(value.trim())),
  );
}

const referenceRs = referenceTable("RS_BLOCK_TABLE");
const referenceAlignment = referenceTable("PATTERN_POSITION_TABLE");
const actualRs = elmTable("-- BEGIN RS BLOCK TABLE", "-- END RS BLOCK TABLE");
const actualAlignment = elmTable("-- BEGIN ALIGNMENT TABLE", "-- END ALIGNMENT TABLE");

assert.equal(actualRs.length, 160, "Tables.elm must contain 160 RS entries");
assert.deepEqual(actualRs, referenceRs, "RS table transcription differs from qrcode-generator");
assert.equal(actualAlignment.length, 40, "Tables.elm must contain 40 alignment rows");
assert.deepEqual(actualAlignment, referenceAlignment, "Alignment table transcription differs");

function totals(entry) {
  const result = { blocks: 0, totalCodewords: 0, dataCodewords: 0 };
  for (let index = 0; index < entry.length; index += 3) {
    const [count, total, data] = entry.slice(index, index + 3);
    result.blocks += count;
    result.totalCodewords += count * total;
    result.dataCodewords += count * data;
  }
  return result;
}

for (let version = 1; version <= 40; version += 1) {
  for (let eccIndex = 0; eccIndex < 4; eccIndex += 1) {
    const index = (version - 1) * 4 + eccIndex;
    assert.deepEqual(
      totals(actualRs[index]),
      totals(referenceRs[index]),
      `RS totals differ at version ${version}, ECC index ${eccIndex}`,
    );
  }
}
console.log("Verified all 160 RS entries, block totals, and 40 alignment rows");

qrcode.stringToBytes = (value) => Array.from(new TextEncoder().encode(value));

function modeFor(value) {
  if (/^[0-9]*$/.test(value)) return "Numeric";
  if (/^[0-9A-Z $%*+\-./:]*$/.test(value)) return "Alphanumeric";
  return "Byte";
}

function bchDigit(value) {
  let digit = 0;
  while (value !== 0) {
    digit += 1;
    value >>>= 1;
  }
  return digit;
}

function bchFormat(data) {
  const generator = 0x537;
  let remainder = data << 10;
  while (bchDigit(remainder) - bchDigit(generator) >= 0) {
    remainder ^= generator << (bchDigit(remainder) - bchDigit(generator));
  }
  return ((data << 10) | remainder) ^ 0x5412;
}

const formatEccBits = { L: 1, M: 0, Q: 3, H: 2 };

function readMask(code, ecc) {
  const count = code.getModuleCount();
  let observed = 0;
  for (let index = 0; index < 15; index += 1) {
    const column = index < 8 ? count - index - 1 : index < 9 ? 7 : 14 - index;
    if (code.isDark(8, column)) observed |= 1 << index;
  }
  for (let mask = 0; mask < 8; mask += 1) {
    if (observed === bchFormat((formatEccBits[ecc] << 3) | mask)) return mask;
  }
  throw new Error("Could not decode fixture mask");
}

function fixture(name, text, ecc, expectedVersion) {
  const code = qrcode(0, ecc);
  code.addData(text, modeFor(text));
  code.make();
  const count = code.getModuleCount();
  const version = (count - 17) / 4;
  if (expectedVersion !== undefined) {
    assert.equal(version, expectedVersion, `${name}: unexpected reference version`);
  }
  const rows = [];
  for (let row = 0; row < count; row += 1) {
    let line = "";
    for (let column = 0; column < count; column += 1) {
      line += code.isDark(row, column) ? "1" : "0";
    }
    rows.push(line);
  }
  return { name, text, ecc, version, mask: readMask(code, ecc), rows };
}

const threeHundred = "qrkr-".repeat(60);
assert.equal(threeHundred.length, 300);

const fixtures = [
  fixture("HELLO WORLD at M", "HELLO WORLD", "M", 1),
  fixture("URL at Q", "https://example.com/qrkr/design?output=svg", "Q", 4),
  fixture("300 bytes at L", threeHundred, "L"),
  fixture("300 bytes at M", threeHundred, "M"),
  fixture("300 bytes at Q", threeHundred, "Q"),
  fixture("300 bytes at H", threeHundred, "H"),
  fixture("numeric", "0123456789012345678901234567890123456789", "M"),
  fixture("alphanumeric", "HELLO WORLD 123 $%*+-./:", "M"),
  fixture("UTF-8 CJK and emoji", "QR 😀 こんにちは 世界", "M"),
  fixture("version 40", "x".repeat(2900), "L", 40),
];

function elmString(value) {
  return JSON.stringify(value);
}

const fixtureLines = fixtures.map((item) => `    { name = ${elmString(item.name)}
    , text = ${elmString(item.text)}
    , ecc = ${item.ecc}
    , version = ${item.version}
    , mask = ${item.mask}
    , rows =
        [ ${item.rows.map(elmString).join("\n        , ")}
        ]
    }`);

const output = `module Fixtures exposing (Fixture, fixtures)

import Qrkr.Design exposing (Ecc(..))


type alias Fixture =
    { name : String
    , text : String
    , ecc : Ecc
    , version : Int
    , mask : Int
    , rows : List String
    }


fixtures : List Fixture
fixtures =
    [ ${fixtureLines.join("\n    , ")}
    ]
`;

const destination = new URL("../tests/Fixtures.elm", import.meta.url);
fs.writeFileSync(destination, output);
const formatted = spawnSync("npx", ["elm-format", "--yes", "tests/Fixtures.elm"], {
  cwd: new URL("..", import.meta.url),
  stdio: "inherit",
});
if (formatted.status !== 0) {
  throw new Error("elm-format failed for generated fixtures");
}
console.log(`Generated ${fixtures.length} reference QR fixtures`);
