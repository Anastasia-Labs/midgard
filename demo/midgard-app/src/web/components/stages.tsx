import { type Stage } from "../progress.js";

const SPOKEN: Readonly<Record<Stage["state"], string>> = {
  done: "Done",
  current: "In progress",
  ahead: "Not yet",
  failed: "Failed",
};

export const Stages = ({ stages }: { readonly stages: readonly Stage[] }) => (
  <ol className="stages">
    {stages.map(({ name, state, detail }) => (
      <li key={name} data-state={state}>
        <strong>
          {name}
          <span className="sr-only">. {SPOKEN[state]}</span>
        </strong>
        {detail === undefined || state === "done" ? null : (
          <span>{detail}</span>
        )}
      </li>
    ))}
  </ol>
);
