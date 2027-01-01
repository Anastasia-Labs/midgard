import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

/** The descriptor a validation-trace member commits, read from its bytes. */
export const validationTraceDescriptor = (member: {
  readonly valueCbor: Buffer;
}): SDK.ValidationTraceDescriptor =>
  Data.from(member.valueCbor.toString("hex"), SDK.ValidationTraceDescriptor);
