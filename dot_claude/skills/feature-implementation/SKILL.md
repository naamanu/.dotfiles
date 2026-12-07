---
name: feature-implementation
description: Implement a product feature or cross-cutting ticket as a repository-native, tested vertical slice. Use when a coding task spans meaningful behavior and no stack-specific skill covers it; do not use for a trivial edit, for discovery or review alone (codebase-investigator, engineering-review), for Python/Django or TypeScript application work (python-application-engineering, typescript-application-engineering), for restructuring without a behavior change (refactor-plan), or for the whole ticket pipeline (product-ticket-delivery).
---

# Feature Implementation

Deliver the smallest coherent change that satisfies the product contract without erasing the
repository's conventions or anyone's unrelated work. The failure this exists to prevent is the
feature that works on the happy path, in a style the codebase does not use, with a diff twice
the size of the ticket.

## Ground the change

Read every applicable repository instruction first. Then inspect status, manifests, entry
points, the nearest existing implementation, tests, schemas, configuration, and relevant
history before editing anything. For a change that touches many files, send the `Explore` agent
to map them and keep only its conclusions; for one where the approach itself is uncertain, use
plan mode and get the plan agreed before writing code.

Translate the request into observable acceptance criteria, and name the user path, the
invariants, the trust boundaries, the compatibility surface, and the operational effects.
Capture the smallest relevant green baseline so that a failure which already existed is never
mistaken for one the change introduced. Do not add a production dependency, alter an external
system, or widen the ticket without explicit approval.

## Build the vertical slice

Follow the repository's architecture, naming, package manager, and test conventions unless
evidence supports a scoped departure. Keep each business invariant at the one boundary that owns
it, not copied across adapters and UI paths; validate untrusted input and enforce authorization
at the boundary that owns the resource.

A slice is not finished at success. Cover the states that make the behavior usable where they
apply: invalid input, empty or missing data, permission denial, dependency failure, retry, and
recovery. For a screen, `interface-states` has the full inventory.

Make schema, API, event, and configuration changes compatible across the deployment window,
separating expansion, migration, enforcement, and cleanup when one step would break running
processes or existing rows. Add observability where an operator must tell success, expected
rejection, dependency failure, and a defect apart.

Keep the edits focused. Preserve the user's changes, and refuse the opportunistic refactor that
does not reduce delivery risk. Work in small increments: after each risky boundary change, run
the narrowest check that could falsify it. Prefer behavior-level tests for the acceptance
criteria and focused tests for failure paths and invariants; `test-strategy` decides the level
when that is unclear.

## Validate and hand off

Run the tests, formatting, lint, type, build, and migration checks the repository requires, in
proportion to risk. Read the final diff and status for accidental files, generated artifacts,
secrets, debug code, stale comments, and unrelated edits; `/code-review` gives a mechanical
second pass over the same diff.

Hand off with the behavior delivered, the key design choice, the boundaries changed, the
commands run with their exact outcomes, the evidence for each acceptance criterion, any
migration or rollout steps, and what remains uncertain. Never report a check as passing that
was not run. Do not commit, push, or open a pull request unless the user asked for it;
`pr-review-handoff` covers that boundary.
