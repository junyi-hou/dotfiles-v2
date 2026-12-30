---
name: development-loop
description: Complete a feature or fix from an existing linked worktree or a new task branch through tests, pull request review, rebase merge, and cleanup.
---

# Development Loop

Use this skill when the user requests the full development loop. Apply any
`development-loop` exception in `AGENTS.md` before asking for confirmation.
If the exception covers PR creation or merge, run the command when its workflow
conditions are met. Follow active tool approval requirements.

## Track progress

Before step 1, record the workflow steps in a progress tracker. Update the
status of each step when you start it and when you complete it.
- In Omnigent, use tasks: write the plan with `sys_journal_write_plan` and
  update each step with `sys_journal_write_status`.
- In a native agent, use its plan or todo tool.

## Branch and test

1. Check the worktree and staging area for existing changes. Use
   `git worktree list --porcelain` to identify the current worktree. The first
   entry is the main worktree. Fetch `origin` with `git fetch origin`. Use
   `git remote show origin` to identify its default branch. Use the fetched
   `origin/<default-branch>` as the base and `<default-branch>` as the PR target.
   - In a linked worktree, keep its current branch as the task branch.
     Rebase it with `git rebase origin/<default-branch>` before starting work.
     Preserve existing work if the rebase would disturb it.
   - In the main worktree, create a task branch from the fetched base. Use a
     separate worktree if switching branches or staging files would disturb the
     user's work.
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
6. Push the task branch and open a pull request against the default branch. Monitor CI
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

8. Check that GitHub reports the pull request as merged. Delete a task branch
   only if it still points to the verified pull request head. Apply the cleanup
   exception in `AGENTS.md` if it covers the deletion.
   - Delete the remote task branch with
     `git push --force-with-lease=refs/heads/<branch>:<verified-sha> origin :refs/heads/<branch>`.
     The lease prevents deletion if the remote branch moved.
   - Always delete the local task branch. Keep the worktree. Check the branch
     head again before deletion.
     - In the main worktree flow, switch to `<default-branch>` first.
     - In a linked worktree, detach HEAD with
       `git switch --detach origin/<default-branch>` first.
     - If Git refuses deletion because a rebase merge changed the commit IDs,
       use `git branch -D <branch>`.
     - If the switch would discard uncommitted work, leave the branch in place
       and report why.
9. After GitHub reports the pull request as merged, fetch `origin` again from
   the main worktree. Switch to `<default-branch>` if the switch preserves the
   user's work. Run `git merge --ff-only origin/<default-branch>` to update the
   local default branch. If local changes prevent the update, or if local
   commits prevent the branch from matching `origin/<default-branch>`, preserve
   the user's work and report the blocker.
