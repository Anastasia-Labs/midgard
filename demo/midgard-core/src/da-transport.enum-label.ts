import { asArray, asBigInt, asBytes } from "./codec/cbor.js";
import {
  MidgardTxCodecError,
  MidgardTxCodecErrorCodes,
} from "./codec/errors.js";

type NumericEnumTable = Readonly<Record<string, number>>;

type NumericEnumLabel<T extends NumericEnumTable> = Extract<keyof T, string>;

export const fail = (
  code: (typeof MidgardTxCodecErrorCodes)[keyof typeof MidgardTxCodecErrorCodes],
  message: string,
  detail?: string,
): never => {
  throw new MidgardTxCodecError(code, message, detail);
};

export const enumCode = <T extends NumericEnumTable>(
  table: T,
  label: NumericEnumLabel<T>,
  fieldName: string,
): number => {
  const code = table[label];
  if (code === undefined) {
    fail(
      MidgardTxCodecErrorCodes.InvalidFieldType,
      `${fieldName} has unsupported enum label`,
      String(label),
    );
  }
  return code!;
};

export const enumLabel = <T extends NumericEnumTable>(
  table: T,
  code: number,
  fieldName: string,
): NumericEnumLabel<T> => {
  for (const [label, candidateCode] of Object.entries(table) as [
    NumericEnumLabel<T>,
    number,
  ][]) {
    if (candidateCode === code) {
      return label;
    }
  }
  return fail(
    MidgardTxCodecErrorCodes.SchemaMismatch,
    `${fieldName} has unsupported enum code`,
    String(code),
  );
};

export const ensureUint = (value: unknown, fieldName: string): number => {
  const int = asBigInt(value, fieldName);
  if (int < 0n || int > BigInt(Number.MAX_SAFE_INTEGER)) {
    fail(
      MidgardTxCodecErrorCodes.InvalidFieldType,
      `${fieldName} must be a safe unsigned integer`,
      int.toString(),
    );
  }
  return Number(int);
};

const stringValue = (value: unknown, fieldName: string): string => {
  if (typeof value !== "string") {
    fail(
      MidgardTxCodecErrorCodes.InvalidFieldType,
      `${fieldName} must be a string`,
    );
  }
  return value as string;
};

export const exactStringEnumValue = <
  T extends Readonly<Record<string, string>>,
>(
  table: T,
  value: unknown,
  fieldName: string,
): T[keyof T] => {
  const exact = stringValue(value, fieldName);
  if (!Object.values(table).includes(exact)) {
    fail(
      MidgardTxCodecErrorCodes.SchemaMismatch,
      `${fieldName} is not supported by DA transport V1`,
      exact,
    );
  }
  return exact as T[keyof T];
};

export const fixedArray = (
  value: unknown,
  expectedLength: number,
  fieldName: string,
): unknown[] => {
  const arr = asArray(value, fieldName);
  if (arr.length !== expectedLength) {
    fail(
      MidgardTxCodecErrorCodes.SchemaMismatch,
      `${fieldName} must have exactly ${expectedLength} elements`,
      `length=${arr.length}`,
    );
  }
  return arr;
};

export const ensureByteLength = (
  value: Uint8Array,
  expectedLength: number,
  fieldName: string,
): Buffer => {
  const bytes = Buffer.from(value);
  if (bytes.length !== expectedLength) {
    fail(
      MidgardTxCodecErrorCodes.InvalidFieldType,
      `${fieldName} must be ${expectedLength} bytes`,
      `length=${bytes.length}`,
    );
  }
  return bytes;
};

export const bytesValue = (value: unknown, fieldName: string): Buffer =>
  asBufferView(asBytes(value, fieldName));

const asBufferView = (value: Uint8Array): Buffer =>
  Buffer.isBuffer(value)
    ? value
    : Buffer.from(value.buffer, value.byteOffset, value.byteLength);
