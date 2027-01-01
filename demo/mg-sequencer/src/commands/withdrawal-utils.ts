import * as SDK from "@al-ft/midgard-sdk/core";
import {
  type Credential,
  credentialToAddress,
  type Network,
} from "@lucid-evolution/lucid";

export const addressDataToBech32 = (
  network: Network,
  address: SDK.AddressData,
): string => {
  const paymentCredential = credentialFromAddressData(
    address.paymentCredential,
  );
  if (address.stakeCredential === null) {
    return credentialToAddress(network, paymentCredential);
  }
  if ("Inline" in address.stakeCredential) {
    return credentialToAddress(
      network,
      paymentCredential,
      credentialFromAddressData(address.stakeCredential.Inline[0]),
    );
  }
  throw new Error("Pointer stake credentials are not supported by this CLI.");
};

const credentialFromAddressData = (credential: SDK.CredentialD): Credential => {
  if ("PublicKeyCredential" in credential) {
    return {
      type: "Key",
      hash: credential.PublicKeyCredential[0],
    };
  }
  return {
    type: "Script",
    hash: credential.ScriptCredential[0],
  };
};
