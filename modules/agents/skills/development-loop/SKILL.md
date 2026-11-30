---
name: development-loop
description: Complete a feature or fix from a fresh main branch through tests, pull request review, rebase merge, and branch cleanup.
---

# Development Loop

Use this skill when the user requests the full development loop. Apply any
`development-loop` exception in `AGENTS.md` before asking for confirmation.
If the exception covers PR creation or merge, run the command when its workflow
conditions are met. Follow active tool approval requirements.

## Branch and test

1. Check the worktree and staging area for existing changes. Use a separate
   worktree if switching branches or staging files would disturb the user's work.
   Fetch the latest `main` from the repository's remote. Create the task branch
   from the fetched `main`.
2. Add or update unit tests to specify the expected behavior. Run the new or
   changed tests before implementation to check that they detect the missing
   behavior. Implement the feature or fix.
3. Run the repository's unit tests locally. Use the command from the repository
   instructions or CI. Fix failures and rerun the suite until it passes. Report
   a blocker if a failure prevents verification and you cannot resolve it
   within the task.
4. Update integration tests if the change affects covered behavior or needs new
   integration coverage. Run the affected integration tests with the commands
   from the repository instructions or CI. If a test can only run in CI, check
   its result there. If you change code or unit tests again, rerun the unit
   suite. Rerun any integration tests affected by the new changes.

## Commit, review, and merge

5. Stage only the changes for this task. Check the staged diff. Use the
   `commit-message` skill to draft the message if available. Otherwise, use the
   repository's Conventional Commits format. Create the commit in this
   workflow after any required confirmation.
6. Push the task branch and open a pull request against `main`. Monitor CI
   through completion. Check for review comments, including inline comments.
   Address review feedback and fix failures caused by the change. Verify each
   new revision locally, commit and push it, then repeat the CI and review checks.
7. Check that the latest pull request head matches the revision you verified.
   Wait for all CI tests and required checks to pass. Check that required
   reviewers, if any, approved that revision and that review feedback is addressed.
   Recheck the pull request immediately before merging. Use
   `gh pr merge --rebase --match-head-commit <verified-sha>` for the pull request.
   If the head changed, verify the new revision before retrying.

## Clean up

8. Confirm that GitHub reports the pull request as merged. Delete the local
   and remote task branches if they still exist and point to the verified head
   of the merged pull request. Apply the cleanup exception in `AGENTS.md` if
   it covers the deletion. Preserve all uncommitted work.
   For remote deletion, use `git push --force-with-lease=refs/heads/<branch>:<verified-sha> <remote> :refs/heads/<branch>`
   so Git rejects the deletion if the remote branch has moved.
   After a rebase merge, Git can refuse local deletion because the commit IDs
   changed. Use the verified head of the merged pull request to justify forced
   local deletion. If cleanup would discard work, leave the branch in place
   and report why.
