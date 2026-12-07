---
name: python-application-engineering
description: Architect, implement, or optimize a production Python application, including Django systems — domain boundaries, data integrity, transactions, background work, operability, and version-aware framework decisions. Use for cross-cutting Python or Django application work where architectural judgment is needed; do not activate for a small isolated Python edit, for reviewing a diff (engineering-review or /code-review), or for a security assessment (python-django-security-review).
---

# Python Application Engineering

Ship the product change without erasing the decisions already encoded in the application.
Evidence from the repository and its exact dependency versions outranks any generic Python or
Django convention — the convention was written for a codebase that is not this one.

## Establish the local contract

1. Read the repository's instructions, manifests and lockfiles, supported Python version,
   framework settings, executable entry points, deployment configuration, and the tests near
   the affected behavior.
2. Trace one representative user or system flow through input validation, domain rules,
   persistence, side effects, and response handling. Name the invariants the change must
   preserve.
3. Capture a baseline with the project's existing test, type, lint, migration, and build
   commands, and separate pre-existing failures from introduced ones before touching anything.
4. Keep the repository's package manager, layout, framework idioms, and validation stack
   unless the task gives a concrete reason to change them.

Read `references/python-practices.md` when the decision is about the language, packaging,
typing, concurrency, or testing. For Django work, also read `references/django-practices.md`.
Match every version-sensitive claim to the versions the repository actually installs.

## Design for production behavior

Keep transport, domain, persistence, and integration concerns distinguishable. A view,
command, consumer, or task adapts inputs and outputs; it must not become the only place a
business invariant lives.

Parse and validate external data at the boundary. Type hints help static reasoning and do
nothing at runtime for an HTTP body, an environment value, a queue message, database JSON, or
a third-party response.

Put concurrency-sensitive invariants in the database when it can enforce them; application
checks are for helpful errors, not the sole guard against a race. Make the unit of consistency
explicit: keep transactions short, and trigger irreversible external effects only after commit
or through a durable handoff. Anything that can be redelivered needs an idempotency rule, an
ownership rule, a bounded retry policy, and an observable terminal failure.

Treat async as an execution model, not a style. Confirm the whole call path and its
dependencies are async-safe, and measure that concurrency relieves a real workload constraint.

Preserve causal exceptions internally. At public boundaries, expose stable, non-sensitive
errors and log enough to diagnose the failed operation without leaking secrets or personal
data.

## Implement a coherent vertical slice

Prefer the smallest end-to-end slice that delivers usable behavior, including permissions,
validation, empty and error states, persistence, and operational visibility. Evolve schemas
and public interfaces compatibly across the deployment window, separating expansion, backfill,
enforcement, and cleanup when a one-step rollout would break old processes or existing rows.

Keep background work durable when its completion matters: process memory is never
authoritative for work ownership, quotas, locks, idempotency, or cross-instance coordination.
Add observability at the boundary that owns the outcome. Optimize demonstrated bottlenecks
only, with the workload and the before-and-after evidence recorded.

## Validate and hand off

Start with the narrowest decisive tests, then run the broader repository gates in proportion
to the change. Test observable contracts, authorization, invalid input, transaction rollback,
retry behavior, and compatibility where relevant. For a deployment-affecting Django change,
run the system checks against the repository's production settings.

Report what changed, why the boundary is the right one, the commands run and their results,
migration or rollout requirements, operational signals, and residual uncertainty. Do not claim
a security, reliability, or performance property that was not verified.
