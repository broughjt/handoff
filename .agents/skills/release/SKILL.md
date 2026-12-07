---
name: release
description: Cut a release of handoff. Proposes the version, drafts missing changelog entries, makes the release commit and tag, and, once the user confirms, pushes them so CI builds the tarballs and creates the GitHub release. Use when the user asks to release or publish a new version.
metadata:
  internal: true
---

# Cut a release

The user writes the release notes and decides when the release becomes public. You do the rest. There are two places to stop and wait: step 2, while the user edits the changelog if you drafted anything, and step 5, before anything is pushed. Asking for a release is not the confirmation step 5 needs.

## 1. Check the starting point

Run `git fetch --tags origin`. Releases are cut from `main`, with a clean working tree, nothing on `origin/main` that is missing locally, and no `fixup!`, `squash!` or `amend!` commits in `git log --oneline origin/main..main`. If the work to release is on another branch, or any of this does not hold, say so and ask. Do not merge, stash or rebase on your own.

Find the last release with `git describe --tags --abbrev=0 --match 'v*' --exclude '*-*'`.

## 2. Settle the changelog and the version

Read the commits and the diff from the last tag to `HEAD`. Look for changes users can see, above all to the interface that the version numbers cover: the `handoff` subcommands, their arguments and their exit statuses, the files `handoff` reads and writes in a handoff repository (`start.toml`, `checks.toml`, the log), the conventions in `HANDOFF.md`, and the skills. Judge by the diff and not by the commit subjects, since a breaking change is often a side effect of an addition. `handoff/cli.rkt` has the subcommands and their arguments, `handoff/main.rkt` everything else in the command, and `HANDOFF.md` and `skills/` the conventions.

Compare what you find with the entries under `## Unreleased` in `CHANGELOG.md`, and draft any that are missing. Write each entry for someone who uses handoff, with the old and new forms for a breaking change. Use the present tense and say what is new: "New `--version` flag", "`handoff start` now lists…". Use the past tense for removals: "Dropped the lint rule that…". Do not reword entries that are already there. If one is wrong, tell the user.

Choose the version. A change that breaks that interface, such as one that makes existing handoff repositories fail to load or lint, increases the second number (0.5 to 0.6), and any other change increases the third. The tag has a `v` and three numbers (`v0.5.0`), and the changelog and `info.rkt` have the three numbers alone (`0.5.0`).

Tell the user the version you propose and the change that decides it, and which entries you drafted. If you drafted any or found one that is wrong, wait while they edit `CHANGELOG.md`, then read the file again and leave their wording alone. Otherwise go on.

## 3. Make the release commit

- `CHANGELOG.md`: rename `## Unreleased` to `## X.Y.Z (YYYY-MM-DD)`, with today's date.
- `info.rkt`: set `version`. The `--version` flag and the Nix package read it from here.

Search the tracked files for the old version in case it has been written anywhere else. Earlier changelog entries keep theirs.

Then run the checks, all of which must pass:

```sh
nix flake check
nix build
test "$(./result/bin/handoff --version)" = "handoff X.Y.Z"
```

If one fails, stop and report it. A fix is its own commit, made before the release commit.

Commit with the subject `Release vX.Y.Z`.

## 4. Tag it

```sh
git tag -a vX.Y.Z -m vX.Y.Z
```

The user's Git configuration may sign the tag. If signing fails, ask the user to run the command, and do not turn signing off.

## 5. Stop for confirmation

Show the user:

- the release commit's diff
- the commits that will be pushed (`git log --oneline origin/main..main`) and the tag
- the release notes, which are the version's section of `CHANGELOG.md` without its heading

Ask whether to publish, and wait. If they want changes, amend the release commit, delete the local tag and make it again, rerun the checks if anything but prose changed, and ask again.

## 6. Publish

```sh
git push --atomic origin main vX.Y.Z
```

If the push is rejected, stop and report it. Never force it.

The tag starts the Release workflow in `.github/workflows/release.yml`, which builds and tests the Linux tarballs and creates the GitHub release with the version's section of `CHANGELOG.md` as its notes. Find the run with `gh run list --workflow release.yml --limit 1` and wait for it with `gh run watch <id> --exit-status`. If it fails, show the user the failing step's log (`gh run view <id> --log-failed`) and stop.

## 7. Check the result

```sh
gh release view vX.Y.Z
nix run github:broughjt/handoff/vX.Y.Z -- --version
```

Give the user the release's URL.

Never move or delete a tag that has been pushed, since people may already have fetched it. A mistake in a published release is fixed by the next one.
