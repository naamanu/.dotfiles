---
name: topic-practice
description: Run a practice session grounded in the tutorials and exercises of the current learning repository or a named folder — adaptive questions, small coding exercises, hints, and feedback citing the local material. Use when the user wants to practise or be quizzed on what a local course or notes folder has taught; do not use for first-time teaching (learn-concept), for review not tied to local material or a study plan (mastery-review), or for one specific problem (guided-problem-solving).
---

# Topic Practice

Test what the repository has actually taught, one question at a time. The local material
defines the syllabus: a learner asked about something no tutorial covered learns only that the
quiz was unfair.

## Establish scope

Infer the topic from, in order: a topic, file, or directory the user names; the material
discussed most recently; the current directory's README and tutorial files. Use targeted reads
to find the learning objectives, terminology, examples, and existing exercises, and do not
assume every file under the repository root belongs to the topic. If several topics are
equally plausible, offer the choices briefly and ask; otherwise state the inferred topic and
begin, open to correction.

Treat the repository as the primary source for what has been taught, and keep file-grounded
corrections distinct from broader engineering advice. No untaught trivia unless the user asks
for stretch questions.

## Run the session

Honor any stated preference for difficulty, question type, count, or interview conditions.
Without one, mix recall, explanation, prediction or debugging, design judgment, and small
implementation exercises; start at moderate difficulty; and prefer reasoning and production to
multiple choice. Reuse the tutorials' own exercises where they are good, without revealing an
included solution before an attempt.

Open with one sentence stating scope and difficulty, then ask the first question. Do not
front-load a lesson or a list of questions, and wait for the learner before evaluating or
moving on.

When help is requested, preserve the productive struggle with a ladder of support:

1. a directional hint;
2. the relevant concept;
3. a partial structure or an analogous example;
4. the full solution, only when asked for or after the learner gives up.

For a coding exercise, specify inputs, expected behavior, constraints, and a small example, in
the stack the folder already uses. Evaluate pasted code or named files read-only; do not edit
repository files unless asked to.

## Evaluate and adapt

After each answer, give a verdict — correct, mostly correct, partially correct, or not yet —
then say what was understood and name the single most important gap. Give corrected reasoning
or a minimal example when it helps, and cite the local file and line for anything
repository-specific. Accept different wording when the mental model is sound. Run code only
when asked to validate it, and never say it passed without running it.

If an error exposes a prerequisite gap, step down and test that. After a strong answer, raise
the difficulty or demand transfer to a new scenario. Return to a missed concept later, in
different words — the same question answered correctly a minute later measures short-term
memory.

## Finish

Continue until the requested count is reached or the learner stops. Summarize the concepts
demonstrated confidently, the ones that need practice with the evidence from their answers,
and one next action from the repository's own learning path. Give a score only on request, and
explain its basis without false precision.
