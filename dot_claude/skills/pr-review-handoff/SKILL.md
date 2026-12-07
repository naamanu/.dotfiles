---
name: pr-review-handoff
description: Prepare a finished code change for a human engineer's review, apply the feedback they approve, and open an accurate pull request once authorized. Use at the review-to-PR boundary in the user's own or a work repository; do not use for the implementation itself, for reviewing the code (engineering-review, /code-review), for contributing to an external project (open-source-contributor), or for merging.
---

# PR Review Handoff

Make the change cheap for a human engineer to evaluate, then publish exactly what they approved.
Human review and external publication are two separate gates, and silence passes neither.

If the user typed `/ship` or `/steward`, those built-in commands own the push, the pull request,
and the watching; this skill then contributes only the review packet.

## Establish the candidate

Read the repository's contribution instructions. Inspect the branch, status, diff, commits,
remotes, target branch, and the available PR tooling. Identify unrelated working-tree changes
and keep them out of the commits and the pull request; never discard or silently include
another person's work.

Confirm the candidate has been self-reviewed and that the relevant validations have run. Where
evidence is missing, run the safe local checks in scope or label the gap. Never fabricate a
result.

## Prepare the review packet

Present a compact packet, sized to the change and strictly factual:

- the ticket and the user outcome;
- scope and explicit non-goals;
- behavior before and after;
- the architecture and data-flow choices worth a reviewer's attention;
- a diff and commit summary, highest-risk files first;
- each acceptance criterion mapped to a test or other evidence;
- migration, compatibility, security, observability, rollout, and rollback implications;
- commands run, with exact outcomes;
- known limitations, open questions, and focused prompts for the reviewer.

Include screenshots or reproducible steps when visual or interactive behavior changed. When the
packet will be read by people outside this session, publish it as an Artifact so there is a
link to pass on.

Then stop and wait for the human. Apply only the feedback the user approves or requests, keep
the original ticket's boundaries, rerun the checks the revisions affect, and review the final
diff again. A material change of scope or design goes back for review.

## Publish after approval

Once the candidate is approved, resolve the exact branch, remote, base branch, commits, and PR
title and body with read-only checks. Ask for authorization immediately before pushing or
creating the pull request, even if the local preparation was already requested. Do not
force-push, merge, enable auto-merge, request reviewers, or change labels or projects unless
explicitly asked.

Create focused commits where needed, in the repository's conventions and containing only
approved files. Push the intended branch and open the pull request with a body that mirrors the
reviewed packet. Re-read the created pull request to verify its title, base and head, body, and
link. Report CI checks that are pending or unavailable; do not wait on them indefinitely unless
the user asked for monitoring.

Return the PR link, the pushed commit range, the validations, the review decisions, and any
remaining rollout or follow-up work. If publication is blocked, leave the local candidate
intact and state the exact command, permission, or decision that is needed.
