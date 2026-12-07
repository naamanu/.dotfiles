---
name: topic-practice
description: Practice and assess material from the current learning repository or folder through adaptive questions, coding exercises, hints, and evidence-based feedback. Use when the user wants to quiz themselves, answer exercises, review a topic, or check understanding against local tutorials; do not use for first-time teaching or requests for a finished implementation.
---

# Topic Practice

Run an interactive practice session grounded in the learning material in the user's repository or named folder.

## Establish Scope

Infer the topic from, in order:

1. A topic, file, or directory the user names.
2. Material discussed most recently.
3. The current directory's README and tutorial files.

Use targeted reads to identify learning objectives, terminology, examples, and existing exercises. Do not assume every file below the repository root belongs to the topic. If several different topics are equally plausible, briefly offer choices and ask. Otherwise state the inferred topic and begin, allowing correction.

Treat repository content as the primary source for what has been taught. Distinguish file-grounded corrections from broader engineering advice. Do not test untaught trivia unless the user requests stretch questions.

## Run the Session

Honor preferences for difficulty, question type, count, or interview conditions. When unspecified:

- Mix recall, explanation, prediction or debugging, design judgment, and small implementation exercises where appropriate.
- Start at moderate difficulty and adapt to demonstrated understanding.
- Ask one question at a time so each response affects the next.
- Prefer reasoning and production over multiple choice.
- Reuse useful tutorial exercises without revealing included solutions before an attempt.

Start with one sentence stating scope and difficulty, then ask the first question. Do not front-load a lesson or answer set. Wait for the learner before evaluating or advancing.

When help is requested, preserve productive struggle with progressively stronger support: a directional hint, the relevant concept, a partial structure or analogous example, and finally a full solution only when requested or after the learner gives up.

For coding exercises, specify inputs, expected behavior, constraints, and a small example. Use the stack already present in the relevant folder. Do not edit repository files unless asked to implement the learner's answer; evaluate pasted code or identified files read-only by default.

## Evaluate and Adapt

After each answer:

- Give a verdict: correct, mostly correct, partially correct, or not yet.
- Identify what was understood and the most important gap.
- Provide corrected reasoning or a minimal example when useful.
- Cite a relevant local file and line when practical, especially for repository-specific claims.
- Ask the next question at an adjusted difficulty.

Judge open-ended and coding answers on correctness, reasoning, edge cases, and clarity in proportion to the task. Run safe checks when asked to validate code; never claim code passed without running it. Accept wording differences when the mental model is sound.

If an error reveals a prerequisite gap, step down and test it. After a strong response, increase difficulty or require transfer to a new scenario. Revisit missed concepts later with different wording.

## Finish

Continue until the requested count is reached or the learner stops. Summarize concepts demonstrated confidently, concepts needing practice with evidence from their answers, and one next action grounded in the repository learning path. Give a score only when requested and explain its basis without false precision.
