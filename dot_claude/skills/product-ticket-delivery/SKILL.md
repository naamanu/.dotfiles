---
name: product-ticket-delivery
description: Drive a product engineering ticket end to end — product discovery, codebase investigation, design, implementation, self-review, human review, and the pull request. Use when the user wants a whole ticket delivered; do not use for a single phase (invoke that phase's skill directly), when the user only wants advice, or for a multi-week project (project-planner).
---

# Product Ticket Delivery

Turn a ticket into a reviewable, verified change while keeping one chain of evidence from the
user outcome to the code and its rollout. This skill coordinates the specialist skills; it does
not replace their judgment, and it does not let any phase restart the analysis from nothing.

## Establish the delivery contract

Read the repository's instructions and inspect the working tree before changing anything.
Record the ticket, the target repository, the current branch, the intended outcome, the
constraints, and the definition of done. Preserve unrelated changes and note any validation
that was already failing.

Keep a compact phase ledger in the conversation — current phase, evidence produced, decisions
made, unresolved questions, validation state, next gate — unless the repository asks for a
persistent artifact. Ask the user only when an unresolved choice would materially change
product behavior, architecture, destructive effects, cost, or external state; otherwise make a
reversible assumption and label it.

## Run the pipeline

Invoke each phase's skill when the phase begins, and carry its decisions and evidence forward.

1. **Product discovery — `product-engineering-sense`.** Frame the user, the problem, the
   outcome, the smallest valuable slice, the non-goals, the success signal, the guardrails,
   and the riskiest assumption. Gate: behavior and acceptance criteria are concrete enough to
   evaluate.
2. **Codebase discovery — `codebase-investigator`.** Trace the current path, its invariants,
   ownership boundaries, tests, and likely blast radius, using the `Explore` agent for the
   fan-out search. Gate: the change seam and the affected contracts rest on repository
   evidence.
3. **Design — plan mode, with `systems-design-coach` when the change has real architecture in
   it.** Design only as deep as the change warrants: interfaces, state ownership, data changes,
   failure behavior, compatibility, observability, rollout, and one simpler alternative that
   was rejected. Gate: the path is coherent and the material tradeoffs are explicit.
4. **Implementation.** Route to the most specific skill: `python-application-engineering` for
   cross-cutting Python or Django work, `typescript-application-engineering` for TypeScript,
   `feature-implementation` otherwise. For a mixed-stack slice, use `feature-implementation`
   as the frame and each specialist for its part. Gate: the smallest end-to-end slice works
   and the narrowest decisive validations pass.
5. **Self-review — `engineering-review`, with `/code-review` for the mechanical scan.** Review
   the real diff against the product contract and the design. The implementation request
   already authorizes fixing in-scope findings: fix the consequential ones, rerun the affected
   checks, and review the result again. Gate: no known blocking finding remains, or the
   blocker is stated plainly.
6. **Human review and PR — `pr-review-handoff`.** Prepare the review packet and stop for the
   human. Only after they approve it, ask for authorization for the external write, then push
   and open the pull request. Gate: the pull request exists with accurate evidence, or the
   work ends at a clearly reported approval or permission boundary.

Skip a phase only when it is genuinely irrelevant, and record why. Go back to an earlier phase
when implementation or review invalidates what it assumed.

## Completion standard

Finish with the user outcome delivered, each acceptance criterion mapped to evidence, tests and
checks reported exactly, review findings resolved or disclosed, rollout and rollback needs
stated, and the pull request linked when one was created. Never claim human approval, a passing
test, or production readiness without evidence. Do not add dependencies, push, or create a pull
request without the authorization that step requires.
