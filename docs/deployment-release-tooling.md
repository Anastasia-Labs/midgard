# Deployment release tooling

A public release uses the existing persistent Ed25519 deployment authority. Its
signed manifest identifies the applied contracts, catalogue, reference records
and protocol profile. The release bindings additionally authenticate a canonical
JSON digest of `release-provenance.json`. This authenticates metadata; the
independent compiler and frozen build evidence establish binary correspondence.
Keep the private signing key outside the repository and provide the public trust
root through a separately controlled file. The roots embedded in an authority
file do not establish trust for public startup.

Public full-stack release inputs add `provenanceFile` and
`parameterRegistryFile` to the existing `signingKeyFile`, `programCommitments`
and `fundingProfiles`. Funding profiles are optional for every profile: the list
may be empty, and the watcher prices its reservations from the runtime funding
policy either way. A profile that is supplied must be a genuine measurement for
this deployment and funding wallet. Authoring refuses missing public provenance,
incomplete parameter records, mismatched contract bytes or references, a
supplied profile that belongs to another deployment or wallet, and reuse of a
saved authority for changed release artifacts.

The deployment and reference-publication tools require
`MIDGARD_BLUEPRINT_CLASSIFICATION_FILE` for a public profile. It is an absolute
path to a JSON object mapping every raw blueprint title that the deployment does
not select to an explicit reason. Unknown titles, missing classifications and
deployed titles marked unused are refused. A blueprint can emit identical
programs under spend, mint and else titles; classify these exact raw entries
explicitly.
For an attached deployment, supply `MIDGARD_DEPLOYMENT_PARAMETER_REGISTRY_FILE`
as the absolute path to its retained registry. The tool independently reapplies
its parameters against the current authenticated blueprint and compares every
actual contract byte/hash/purpose/role before using those records.
The tool records ordered parameter declarations and actual applied CBOR, then
writes `<manifest-path>.blueprint-registry.json` with the finalized manifest and
reference identities. Release authoring independently reapplies those parameters
and binds the complete registry digest in the signed provenance.

The provenance schema is `midgard-deployment-release-provenance-v1`. It carries
`sourceRevision`, `deploymentProfileName`, `deploymentProfileDigest`,
`blueprintHash`, `plutarchSourceHash`, `compiler` (version, fork repository/revision
and `plutarchLockHash`), `roleImages` (`node`, `postgres`, `ingress` and `read`, the `mg-node` image: repository
references with SHA-256 digests),
and `evidence` (canonical JSON digests for the independent blueprint rebuild,
frozen build, and parameter registry). Source revisions are full40 hexadecimal
Git commits. Blueprint hashes are hashes of the actual blueprint bytes.

To compare a separately retained release blueprint with two fresh compiler runs:

```sh
node scripts/release/blueprint-rebuild.mjs \
  --root /absolute/source-repository --revision FULL40_SHA \
  --profile preprod-public \
  --release-blueprint /absolute/release/plutus.json \
  --output /absolute/new-evidence-directory
```

The command archives that exact commit twice, installs the pinned pnpm lock,
executes the existing profile build producer in both fresh directories, requires
nonzero unique validator counts, and compares the complete blueprint bytes.
It builds with the Plutarch toolchain pinned in that commit's
`onchain/plutarch/flake.lock` and retains source archives, profile identities,
raw logs and a receipt.
A readiness-cache copy is not an independent compiler run. An existing evidence
destination is refused rather than overwritten.

## Runtime images

The sequencer (`demo/mg-sequencer`), read/RPC replica (`demo/mg-node`),
challenger (`demo/mg-challenger`), DA committee member
(`demo/da-committee-node`) and website (`demo/midgard-app`) build as five
independent images. A service
compiles in its network profile and refuses a deployment made for another.

**The default image is the public one.** A build that names no target gives
`public-final`, compiled for `preprod-public`. It needs two named build
contexts, `release-source` (the repository root) and `onchain` (the directory of
the public `plutus.json` and its `plutus.json.deployment.json`), and
`MIDGARD_RELEASE_REVISION`. It stops with a message when one is missing. From
the repository root:

```bash
node demo/midgard-test-support/preprod-public-profile.js
docker build --file demo/mg-node/Dockerfile \
  --build-context release-source=. \
  --build-context onchain=onchain/plutarch/build/preprod-public \
  --build-arg MIDGARD_RELEASE_REVISION="$(git rev-parse HEAD)" \
  --tag mg-node:public demo
```

The first command builds the public blueprint without changing the checkout's
own profile. `demo/mg-node/compose.yaml` and `demo/mg-challenger/compose.yaml`
pass the same contexts; `MG_NODE_IMAGE` and `MIDGARD_WATCHER_IMAGE` name a
published image to run instead of building.

**A testing image is asked for by name**: `--target checkout-profile` compiles
the profile the checkout selects (`preprod-testing` unless regenerated). The
devnet and testing stacks name it.

The images run as UID and GID 10001. A file mounted into one, such as a key or a
configuration, and a mounted Cardano node socket must be accessible to that
user.

### Published images

`.github/workflows/public-images.yml` builds all five on every pull request that
changes them, starts each, and checks its compiled profile. On a push to
`tx-validation` it pushes the images it checked to
`ghcr.io/anastasia-labs/midgard/<service>`, tagged with the full commit SHA, and
lists their digests in the run's summary. Pin the digest, not the tag. A push
that touches no image input publishes nothing, so take the digest from the last
run that did.

The first push of a new package can fail with `denied` after its layers upload,
although it creates the package. Rerun the failed job.

One manual step remains, once for each image: GHCR creates a package as private.
An organization owner opens the package's settings on GitHub and changes its
visibility to public. Until then nobody outside the organization can pull it.

### Release candidates

Build from the frozen archive's `demo` context, with `release-source` pointing to
that archive's root and `onchain` to the verified public blueprint output.
Supply `MIDGARD_DEPLOYMENT_PROFILE`, `MIDGARD_RELEASE_REVISION` and immutable
`MIDGARD_NODE_BUILD_IMAGE`, `MIDGARD_NODE_RUNTIME_IMAGE`,
`MIDGARD_GO_BUILD_IMAGE`, and `MIDGARD_RUST_BUILD_IMAGE` references as build
arguments. The targets run profile generation inside the image build, verify its
source/profile/compiler binding, build the production closure and carry
`/app/release/build-inputs.json`. The sequencer has an owned `/app/db` directory
for its durable volume. Retain frozen install/build/test receipts and inspect the actual image
contents before assigning release digests; metadata alone does not prove that a
running binary matches source.

Public startup consumes the shared
`@al-ft/midgard-core/deployment-release` verifier. It checks the existing signed
identity against external roots, the mounted finalized manifest and provenance,
and explicit expected source and role-image identities. Missing provenance,
untrusted signers, signature/digest changes, and configuration mismatches are
refused before binding a public listener.

## Signing a release

One command signs a finalized deployment with the release key and writes, into
a new directory, every file public listen and the watcher verify. Build the
tools for the deployment's profile: the manifest verifiers admit only the
compiled profile, and a default build compiles `preprod-testing`. Select the
profile, then rebuild the tools (the build rebuilds the packages it imports):

```sh
node demo/scripts/deployment-profiles.mjs generate preprod-public
pnpm --dir demo/midgard-node-tools run build
```

This is the profile generation the Docker `public-final` targets run inside
their image builds; those images do not carry this command. Generation
rewrites the checkout's selected profile, so sign from a release checkout
rather than a development one.

```sh
node demo/midgard-node-tools/dist/index.js sign-deployment-release \
  --release-input /absolute/release-input.json \
  --deployment-info /absolute/contract-deployment-info.json \
  --blueprint /absolute/plutus.json \
  --output /absolute/new-release-directory
```

The release input is the full-stack one above (its shape is in
[PREPROD_STACK.md](../demo/midgard-node-tools/docs/PREPROD_STACK.md)):
`signingKeyFile` names the Ed25519 PKCS#8 PEM key file, never the key itself.
A public profile also needs `provenanceFile` and `parameterRegistryFile`, the
deploy tool's `<manifest-path>.blueprint-registry.json`, and a provenance whose
`evidence.parameterRegistryDigest` is that registry's digest. A preprod-public
full stack takes the operator's provenance without that digest and writes the
completed provenance and release input into its run directory once the
deployment exists. Supplied funding
profiles also need `--funding-payment-key-hash` of the prover funding wallet.
`programCommitments` may be `{}`: the command derives the one commitment every
release binds, `computation-thread-policy-v1`, the SHA-256 of
`{"computationThreadPolicyId":"<policy id>"}` with the manifest's
`contracts.computationThreadMint.scriptHash`, and refuses a supplied value that
differs from it.
The watcher's release authoring writes the files and reopens them, then the
command checks the signed identity with the shared release verifier against the
written trust roots. A public release is then opened exactly as public listen
opens it, with the provenance's source revision and node, Postgres and ingress
images as the expected identities, so provenance that public listen would
refuse, such as one without an ingress image, is refused here. It prints the
hub-oracle policy id (`MIDGARD_PUBLIC_HUB_ORACLE_POLICY_ID`) and the trust-root
id. An existing output directory is refused; a refused release leaves no output
directory, so the same command can be rerun once the input is corrected.

| File                            | Node public listen                           | Watcher process config                        |
| ------------------------------- | -------------------------------------------- | --------------------------------------------- |
| `deployment-authority.json`     | `MIDGARD_PUBLIC_RELEASE_AUTHORITY_FILE`      | `deploymentAuthorityPath`                     |
| `release-trust-roots.json`      | `MIDGARD_PUBLIC_RELEASE_TRUST_ROOTS_FILE`    |                                               |
| `deployment-manifest.json`      | `MIDGARD_PUBLIC_FINALIZED_MANIFEST_FILE`     | `faultProofInfrastructure.manifestPath`       |
| `contract-deployment-info.json` | `MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH`      | `faultProofInfrastructure.deploymentInfoPath` |
| `release-provenance.json`       | `MIDGARD_PUBLIC_RELEASE_PROVENANCE_FILE`     |                                               |
| `deployment-parameters.json`    | `MIDGARD_DEPLOYMENT_PARAMETER_REGISTRY_FILE` |                                               |
| `blueprint-classification.json` | `MIDGARD_BLUEPRINT_CLASSIFICATION_FILE`      |                                               |
| `rule-bundle.json`              |                                              | `ruleBundlePath`                              |
| `funding-profiles.json`         |                                              | `fundingProfileBundlePath`                    |
| `plutus.json`                   |                                              | `faultProofInfrastructure.blueprintPath`      |

Publish `release-trust-roots.json` through a channel separate from the release
files: public listen trusts only the roots in that file, never the roots inside
an authority file. The watcher has no external root input; it verifies the
authority against the `trustRoots` embedded in it.

## SDK package publish

The npm publish set is `@al-ft/midgard-core`, `@al-ft/midgard-validation`,
`@al-ft/midgard-sdk` and `@al-ft/lucid-midgard`. The owner publishes them at a
release candidate; these steps are prepared and have not been run.

1. Set one exact version in all four `package.json` files on the release commit.
2. Build the four packages from a clean install.
3. Check the publish set:

   ```sh
   node scripts/release/sdk-packages.mjs --root /absolute/repository \
     --output /absolute/new-check-directory
   ```

   The check packs each package, refuses workspace, file, link, git and URL
   dependency specifiers, dependencies on unpublished workspace packages, tests,
   fixtures, key material and hidden files (such as the local build stamps in
   `dist/`) in a tarball, and exports that do not resolve. It
   installs the tarballs together, imports every export by package name,
   requires every export with a `require` condition (the SDK's layer subpaths
   are ESM only), and type-checks each export in the module modes it has. It
   exits nonzero and lists each problem until the set is publishable. Each
   run writes `receipt.json` with
   the tarball SHA-256 digests; publish only from a receipt whose status is
   `passed`.

   Each package's `publishConfig` holds the registry form of its `exports`:
   the workspace-only `midgard-source` condition and test-only exports are
   dropped, and each `require` target gets the `.d.cts` declarations the build
   emits beside it. The check refuses a packed export that is not the registry
   form of its workspace export, so change the two together. Core publishes
   no `imports`: its build inlines the `src` files they name. A package's
   `prepack` and `postpack` run [pack-files.mjs](../scripts/release/pack-files.mjs),
   which puts the repository `LICENSE` in the package only while it is packed.
   Validation imports its Merkle Patricia Forestry as
   `#merkle-patricia-forestry`. Under the workspace-only `midgard-source`
   condition that names the package installed from
   [the vendored tarball](../demo/vendor/README.md). Validation's build copies
   the installed package to `vendor/merkle-patricia-forestry/`, beside `dist`,
   with a `SOURCE.md` that names where the modified source is
   ([vendored-imports.mjs](../demo/scripts/lib/vendored-imports.mjs)); every other
   condition of the entry, and its `publishConfig` (registry) form, points
   there. So the built package, a `pnpm deploy --prod` copy of it (the service
   images) and the registry package all run the vendored code beside its
   MPL-2.0 licence without the package installed, and validation's licence is
   `BUSL-1.1 AND MPL-2.0`. The check compares the packed copy byte for byte
   with the installed package, requires the `SOURCE.md`, requires both
   `imports` forms to point at the copy, and requires the copy's dependencies
   in validation's own. Registry consumers get the unpatched `blake2b`: the
   output is identical; only speed differs.

   The published packages need Node.js 24 or newer (their `engines` field),
   the major CI tests, and TypeScript 5.8 or newer for CommonJS consumers. The type check runs
   TypeScript 5.8 from the SDK's `typescript-5-8` dev dependency.

4. Publish exactly the checked tarballs, in dependency order: core, validation,
   SDK, then lucid-midgard. Compare each digest with the receipt first;
   repacking does not reproduce identical bytes.

   ```sh
   npm publish /absolute/new-check-directory/tarballs/<tarball>.tgz --access public
   ```

5. Install the published versions into an empty project and import each package
   by name before announcing the release.
