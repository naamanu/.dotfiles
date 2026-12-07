---
name: python-django-security-review
description: Review Python and Django application code, settings, data flows, and deployment for credible security and privacy failures — authorization, injection, CSRF and session handling, secrets, and abuse resistance. Use for an implementation-level security assessment or hardening pass on a Python or Django codebase; do not use for a general code review (engineering-review), a quick scan of the current diff (/security-review), design-level threat modeling (security-threat-modeler), compliance certification, or offensive exploitation.
---

# Python/Django Security Review

Find reachable attack paths and proportionate defenses in the application's real deployment
context. A checklist match is not a finding: the failure this exists to prevent is the report
that lists every missing header and misses the view that returns another tenant's data.

Review without modifying code unless the user separately asks for fixes.

## Establish the security contract

Identify the exposed feature, the actors, the tenant or ownership model, the sensitive assets,
the entry points, the trust boundaries, the deployment topology, and the security assumptions.
Trace sensitive data through collection, validation, authorization, storage, rendering,
logging, sharing, and deletion.

Inspect the exact Python and Django versions, middleware order, authentication backends,
settings, routes, forms or serializers, model constraints, templates, uploads, background
jobs, caches, proxies, and the tests on the path under review. A framework default is a
control only while the application has not bypassed or misconfigured it.

Read `references/django-security-controls.md` when working through Django-specific review
targets, and use the documentation for the version the repository installs. OWASP ASVS is a
coverage aid, never evidence of compliance.

## Review attack paths

Work in this order, and spend the time where the evidence is:

1. Authentication, session lifecycle, recovery, and authorization at object, action, role,
   and tenant boundaries.
2. Data integrity and workflow abuse: mass assignment, invalid state transitions, races,
   replay, duplicate work, and side effects that escape rollback.
3. Injection and unsafe interpretation across SQL, shell commands, templates, redirects, file
   paths, deserialization, markup, and outbound requests.
4. Browser and API controls: CSRF, CORS, host validation, cookie attributes, HTTPS, CSP, cache
   behavior, and response data exposure.
5. Secrets, personal data, logging, error handling, backups, retention, and environment
   separation.
6. Availability and abuse resistance: unbounded bodies, uploads, fan-out, queries, recursion,
   concurrency, retries, and expensive unauthenticated work.
7. Dependency, artifact, migration, administration, and deployment risks.

For each suspected issue, prove the user-controlled input, the reachable path, the missing or
bypassable control, and the affected asset. Check the call sites and the middleware before
concluding that a local-looking defect is exploitable. Do not raise severity on a checklist
match alone.

## Produce actionable findings

Each finding carries its severity, confidence, and precise location; the attacker capability
and preconditions; the request, task, or data path that reaches the weakness; the impact and
the affected users or data; the existing controls and why they fall short; the smallest sound
mitigation with any defense-in-depth follow-up; and a test or operational check that verifies
the fix.

Prefer removing dangerous authority or a dangerous data flow over adding detection. Favor
centralized authorization, safe framework primitives, least privilege, secure defaults,
bounded resource use, durable audit events, and supported dependency versions.

Lead with findings in order of risk. If no actionable vulnerability is established, say so and
list the coverage gaps and assumptions that remain. Leave out unnecessary exploit detail,
never reproduce a real secret, and do not call the result a penetration test or a
certification.
