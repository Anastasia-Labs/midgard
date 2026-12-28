#!/usr/bin/env python3
"""convert.py <capture out dir> <fixture dir>: one fixture per captured test file.

Reads the `midgard-emulator-capture/v0` records of each test file and writes
`<fixture dir>/<test file>.json` (schema `midgard-captured/v1`), keeping only
what a Plutus V3 script context needs:

- per file: the blueprint hash, the protocol version, the V3 cost model, the
  transaction ex-unit limit and every resolved input and reference input
  (outputs are immutable, so one table serves every transaction of the file);
- per transaction: the ORIGINAL body bytes (the transaction id is their hash),
  the witness datums as their original bytes, the slot configuration, and per
  redeemer its purpose, index, data, recorded ex-units, script hash and, for a
  real blueprint validator, the index of its application (blueprint title and
  applied parameters) in the file's table of applications.

Reference scripts are kept as hashes. Collateral, vkey witnesses, witness
scripts and auxiliary data are dropped: none is part of a V3 context.
"""
import json
import os
import sys


def head(buf, pos):
    """(major type, argument or None for indefinite, offset after the head)."""
    initial = buf[pos]
    major, info = initial >> 5, initial & 31
    pos += 1
    if info < 24:
        return major, info, pos
    if info == 31:
        return major, None, pos
    width = {24: 1, 25: 2, 26: 4, 27: 8}[info]
    return major, int.from_bytes(buf[pos:pos + width], "big"), pos + width


def end(buf, pos):
    """Offset just past the CBOR item starting at `pos`."""
    major, arg, pos = head(buf, pos)
    if major in (0, 1, 7):
        return pos
    if major in (2, 3):
        if arg is not None:
            return pos + arg
        while buf[pos] != 0xFF:
            pos = end(buf, pos)
        return pos + 1
    if major == 6:
        return end(buf, pos)
    count = None if arg is None else arg * (2 if major == 5 else 1)
    if count is None:
        while buf[pos] != 0xFF:
            pos = end(buf, pos)
        return pos + 1
    for _ in range(count):
        pos = end(buf, pos)
    return pos


def items(buf, pos):
    """Offsets of the items of the array (or the keys and values of the map) at `pos`."""
    major, arg, pos = head(buf, pos)
    if major == 6:  # a set's tag 258
        major, arg, pos = head(buf, pos)
    assert major in (4, 5), f"not an array or map: major type {major}"
    count = None if arg is None else arg * (2 if major == 5 else 1)
    out = []
    while (buf[pos] != 0xFF) if count is None else (len(out) < count):
        out.append(pos)
        pos = end(buf, pos)
    return out


def uint(buf, pos):
    major, arg, _ = head(buf, pos)
    assert major == 0
    return arg


def split_transaction(hex_cbor):
    """(body hex, body keys, witness datums as hex) from a Conway transaction."""
    buf = bytes.fromhex(hex_cbor)
    body, witnesses, *_ = items(buf, 0)
    body_hex = buf[body:end(buf, body)].hex()
    body_entries = items(buf, body)
    keys = [uint(buf, k) for k in body_entries[0::2]]
    datums = []
    wit = items(buf, witnesses)
    for k, v in zip(wit[0::2], wit[1::2]):
        if uint(buf, k) == 4:
            datums = [buf[d:end(buf, d)].hex() for d in items(buf, v)]
    return body_hex, keys, datums


def resolved(utxo):
    assert not utxo.get("unresolved"), f"unresolved input {utxo['txHash']}#{utxo['outputIndex']}"
    assets = []
    for unit, quantity in sorted(utxo["assets"].items()):
        if unit != "lovelace":
            assets.append([unit[:56], unit[56:], quantity])
    return {
        "address": utxo["address"]["hex"],
        "lovelace": utxo["assets"].get("lovelace", "0"),
        "assets": assets,
        "datumHash": utxo["datumHash"],
        "inlineDatum": utxo["inlineDatum"],
        "referenceScript": None if utxo["scriptRef"] is None else utxo["scriptRef"]["hash"],
    }


def redeemer(r, applications):
    origins = {a["blueprint"] for a in r["applications"]}
    assert origins <= {"real", "always-succeeds"}, f"script {r['scriptHash']} is from blueprint {origins}"
    real = [a for a in r["applications"] if a["blueprint"] == "real"]
    # A multi-purpose script can have both mint and spend applications.
    if len(real) > 1:
        purpose = {"reward": "withdraw"}.get(r["purpose"], r["purpose"])
        real = [a for a in real if a["title"].endswith("." + purpose)]
        assert real, f"no matching {purpose} title for {r['scriptHash']}"
    assert len(real) <= 1, f"{len(real)} real titles for one script"
    out = {
        "purpose": r["purpose"],
        "index": r["index"],
        "data": r["dataCbor"],
        "exUnits": {"mem": int(r["exUnits"]["mem"]), "steps": int(r["exUnits"]["steps"])},
        "script": r["scriptHash"],
    }
    if real:
        application = {"title": real[0]["title"], "parameters": [p["cborHex"] for p in real[0]["parameters"]]}
        if application not in applications:
            applications.append(application)
        out["application"] = applications.index(application)
    elif r["applications"]:
        out["stub"] = sorted({a["blueprint"] for a in r["applications"]})[0]
    return out


def convert(directory):
    records = [json.load(open(os.path.join(directory, f))) for f in sorted(os.listdir(directory))]
    fixture = {"schema": "midgard-captured/v1", "source": None, "blueprintSha256": None,
               "protocolMajorVersion": None, "plutusV3CostModel": None, "maxTxExUnits": None, "applications": [], "utxos": {}, "transactions": []}
    body_keys = set()
    for r in records:
        assert r["schema"] == "midgard-emulator-capture/v0" and not r.get("captureError")
        assert r["emulatorAccepted"], f"{r['txHash']} was refused by the emulator"
        shared = {"source": r["test"]["file"], "protocolMajorVersion": r["protocol"]["protocolMajorVersion"],
                  "plutusV3CostModel": r["protocol"]["plutusV3CostModel"],
                  "maxTxExUnits": {"mem": int(r["protocol"]["maxTxExMem"]), "steps": int(r["protocol"]["maxTxExSteps"])}}
        for key, value in shared.items():
            assert fixture[key] in (None, value), f"{key} differs between the records of one test file"
            fixture[key] = value
        for x in r["redeemers"]:
            for a in x["applications"]:
                if a["blueprint"] == "real":
                    assert fixture["blueprintSha256"] in (None, a["blueprintSha256"])
                    fixture["blueprintSha256"] = a["blueprintSha256"]
        for utxo in r["inputs"] + r["referenceInputs"]:
            ref = f"{utxo['txHash']}#{utxo['outputIndex']}"
            entry = resolved(utxo)
            assert fixture["utxos"].setdefault(ref, entry) == entry, f"{ref} resolves two ways"
        body, keys, datums = split_transaction(r["txCbor"])
        body_keys.update(keys)
        fixture["transactions"].append({
            "name": r["test"]["name"],
            "sequence": r["test"]["sequenceInFile"],
            "txHash": r["txHash"],
            "zeroTimeMs": r["emulator"]["zeroTimeMs"],
            "zeroSlot": r["emulator"]["zeroSlot"],
            "slotLengthMs": r["emulator"]["slotLengthMs"],
            "body": body,
            "datums": datums,
            "redeemers": [redeemer(x, fixture["applications"]) for x in r["redeemers"]],
        })
    return fixture, body_keys


def main():
    source, target = sys.argv[1], sys.argv[2]
    os.makedirs(target, exist_ok=True)
    total = 0
    for name in sorted(os.listdir(source)):
        fixture, keys = convert(os.path.join(source, name))
        path = os.path.join(target, f"{name}.json")
        with open(path, "w") as f:
            json.dump(fixture, f, separators=(",", ":"))
            f.write("\n")
        size = os.path.getsize(path)
        total += size
        print(f"{path}: {len(fixture['transactions'])} transactions, {len(fixture['utxos'])} outputs, "
              f"{size} bytes, body keys {sorted(keys)}")
    print(f"total {total} bytes")


if __name__ == "__main__":
    main()
