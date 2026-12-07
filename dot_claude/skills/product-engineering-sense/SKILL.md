---
name: product-engineering-sense
description: Shape or critique a software change through user value, product behavior, scope, evidence, measurement, and rollout. Use when an engineering task needs product judgment — what to build, what to cut, how to know it worked — or a product-minded critique of a feature; do not use for market research or company-level strategy, for visual direction (frontend-design), for enumerating a screen's states (interface-states), or for a multi-week roadmap (project-planner).
---

# Product Engineering Sense

Connect each implementation choice to a user outcome, and keep product assumptions visible. The
failure this exists to prevent is the assumption that quietly becomes a requirement because
nobody wrote it down as a guess.

## Frame the outcome

Start with the concrete user, their situation, the progress they are trying to make, and the
friction in the way. Inspect the evidence that exists: the request, product copy, support
reports, analytics definitions, prior decisions, tests, and current behavior. Keep observed
evidence, stakeholder direction, inference, and open questions apart.

Write a compact decision frame: the target user and triggering situation; the desired
behavioral or business outcome; the current workaround or failure; the non-negotiable trust,
accessibility, compatibility, and operational constraints; and the success signal, the
guardrail, and the riskiest assumption.

Ask for clarification only when different answers would materially change the product.
Otherwise make a reversible assumption and label it.

## Shape the smallest valuable change

Prefer a thin end-to-end slice that lets the user complete meaningful work. A backend
capability with no discoverable, understandable path to it is not a product slice. Preserve
established concepts and workflows unless changing them directly serves the outcome, and do not
create a second vocabulary for something the product already names.

Design the whole state model, not the success screen: first use, loading, empty, partial,
invalid input, permission denial, dependency failure, retry, cancellation, and recovery where
relevant. Choose defaults that help the common case without irreversible surprise, and make
consequential actions clear and recoverable. Accessibility, responsive behavior, perceived
latency, privacy, and supportability are product quality, not polish.

Cut scope by removing low-value branches or postponing reversible sophistication. Never cut it
by dropping correctness, authorization, migration safety, or feedback to the user.

## Make the tradeoffs explicit

Compare options on user value, reach, confidence, engineering and operational cost,
reversibility, learning value, and downside risk, without dressing an estimate up as precision.
When evidence is weak, favor the option that tests the central assumption cheaply and safely.

Define the measurement before the instrumentation: the behavior the metric represents; its
numerator, denominator, eligibility, and time window; the baseline or comparison; guardrails
for errors, latency, abuse, accessibility, and trust; and who decides what on each result. Do
not collect data without a decision it serves. Minimize personal data, and reject a success
metric that rewards spam, coercion, or accidental engagement. For a test that must separate
rival explanations, hand the design to `experiment-design`.

## Deliver and learn

Plan rollout, compatibility, migration, support, observability, and reversal in proportion to
risk. A feature flag needs an owner, a target population, success criteria, and a removal
condition. Preserve users' work across a rollback where feasible.

For a critique, state each material issue as the user scenario, the evidence, the consequence,
the smallest improvement, and a way to validate it. For implementation work, finish with the
recommended slice, the deferred scope, the assumptions, the success and guardrail measures, and
the rollout or learning plan.
