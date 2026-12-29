---
name: editing-agent-instructions
description: Decide whether a rule or lesson should be written down, where it belongs, and what to delete in exchange. Use before adding, changing or removing text in AGENTS.md, docs/agents, a skill or a decision record, or when a lesson or a ruling needs a permanent home.
---

# Editing agent instructions

The root `AGENTS.md` is loaded at the start of every session, so every line in it is
read for every task. Most lessons do not belong there, and many need no text at all.

## Before adding anything

1. **Can the tool do it instead?** Fix the script, the default or the error message so
   the mistake cannot happen or explains itself. A rule about working around a bad tool
   outlives the tool. Write a rule only for what no tool can carry.
2. **Would a reader do something different because of it?** If a competent engineer
   would do the right thing anyway, or the code shows it, leave it out.
3. **What can you delete?** Look first for text on the same subject, and replace it.
   State the net change in lines when you report.

Do not add a lint rule, a hook or a CI check just because it is possible. It has to
prevent a mistake that really happens and costs more than the check does.

## Where it goes

| What you know                               | Where it goes                                                                    |
| ------------------------------------------- | -------------------------------------------------------------------------------- |
| How to do one kind of task, and its traps   | The skill for that task                                                          |
| A fact about one directory                  | The nearest nested `AGENTS.md`                                                   |
| A decision about the protocol or the design | A decision record; [domain.md](../../../docs/agents/domain.md) says which folder |
| What a term means                           | [CONTEXT.md](../../../CONTEXT.md)                                                |
| A fact or rule for every task               | The root [AGENTS.md](../../../AGENTS.md)                                         |

- State each thing in one place and link to it. Two copies drift apart.
- When a decision changes, overwrite its record with the current decision. Git keeps
  the old one.
- A ruling is not recorded until it is committed, or handed over with the path of the
  file that holds it. Private notes and chat reach nobody else.

## How to write it

- Say what is true now, with the reason when it is not obvious. Leave out history,
  ticket labels, dates and counts that go stale.
- Use full, plain sentences, with the trigger first: "Before you change a validator,
  read …".
- Check every command, path and name against the tree by running or opening it.
- When you touch a file and see something untrue in it, fix or delete that too.

## Skills

- `.claude/skills` is a link to `.agents/skills`. There is one copy.
- The description decides when a skill is opened. It says what the skill does and the
  situations that call for it, in at most 320 characters.
- Put in `SKILL.md` what every use needs. A reference file is for detail that only some
  uses need, and the link says when to open it.
- Update `agents/openai.yaml` when the purpose changes.
- `node scripts/ci/check-agent-skills.mjs` and `node scripts/agents/check-doc-links.mjs`
  check the format and the links.
