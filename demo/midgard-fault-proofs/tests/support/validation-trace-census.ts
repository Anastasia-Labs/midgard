import { expectOnchainRefusal } from "./emulator/expect-onchain-refusal.js";
import {
  buildMove,
  cap,
  type Funding,
  type GameScene,
  type Move,
  submitMove,
  threadPays,
  walletPays,
} from "./validation-game-scene.js";

/** Who may make a validation-trace move. */
export type Mover = "anyone" | "prover";

export type MoveShape = {
  readonly funding: Funding;
  /** Whether the transaction carries the fraud prover's signature. */
  readonly signed: boolean;
};

/**
 * One validation-trace step: a validator, a move through it and who may make
 * it. `prepare` sets up a fresh scene with the step's input thread in place
 * and returns the honest move in any funding and signing shape.
 */
export type CensusStep = {
  readonly name: string;
  readonly mover: Mover;
  readonly prepare: () => Promise<{
    readonly scene: GameScene;
    readonly move: (shape: MoveShape) => Move;
  }>;
};

export type CensusVariant = {
  readonly name: string;
  readonly run: () => Promise<void>;
};

const refused = (scene: GameScene, move: Move) =>
  expectOnchainRefusal(() => buildMove(scene, move));

/**
 * The census of one step, each variant on a fresh thread:
 * (a) a lone thread input pays a fee up to the cap, and no more;
 * (b) beside another input, the thread may not lose value, and may keep it;
 * (c) a prover-only move needs the prover's signature; any other move is
 *     open to a third party.
 */
export const censusVariants = (step: CensusStep): readonly CensusVariant[] => [
  {
    name: `${step.name}: a lone thread input pays the fee, up to the cap`,
    run: async () => {
      const { scene, move } = await step.prepare();
      await refused(
        scene,
        move({ funding: { kind: "thread", fee: cap + 1n }, signed: true }),
      );
      await submitMove(scene, move({ funding: threadPays, signed: true }));
    },
  },
  {
    name: `${step.name}: beside another input the thread keeps its value`,
    run: async () => {
      const { scene, move } = await step.prepare();
      await refused(
        scene,
        move({ funding: { kind: "wallet", skim: 1n }, signed: true }),
      );
      await submitMove(scene, move({ funding: walletPays, signed: true }));
    },
  },
  step.mover === "prover"
    ? {
        name: `${step.name}: only the fraud prover may move`,
        run: async () => {
          const { scene, move } = await step.prepare();
          await refused(scene, move({ funding: threadPays, signed: false }));
          await submitMove(scene, move({ funding: threadPays, signed: true }));
        },
      }
    : {
        name: `${step.name}: a third party may move`,
        run: async () => {
          const { scene, move } = await step.prepare();
          await submitMove(scene, move({ funding: threadPays, signed: false }));
        },
      },
];
