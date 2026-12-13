# Working agreements for gnafr

## Geocoding quality, edge cases and performance

- Follow the shared quality and performance requirements in
  [AGENTS.md](AGENTS.md), and read/update
  [the central edge-case register](reports/EDGE_CASE_REGISTER.md) during every
  edge-case investigation. These requirements apply to Claude and Codex.
- Build up durable regression checks as cases are found: correct records,
  plausible wrong candidates, false acceptances and unchanged normal inputs.
  A higher match rate or a nearby coordinate is not proof of a correct address.
- Preserve batch speed. Compare representative workloads against a fixed
  baseline with equal data, settings, cache and threads; warm up and take at
  least three measurements. Investigate repeated median slowdowns over 10%,
  and redesign or defer changes that cause large regressions (over 20%). Record
  measured quality gains and timing costs; do not hide them behind averages.
- Keep the central register current with stable case IDs, examples, status,
  fixes, test links, unresolved questions and an append-only measurement log.
  Keep historical results and state when different datasets or definitions
  make two runs incomparable. Record new work as unreleased until merged.

## Branches and pushing

- Work happens on `development`. When a task is complete, commit and push to
  `origin/development`.
- `main` only changes when Kyle merges (usually a PR from `development`).
  Never merge to `main` yourself.

## Issues and the merge request

- For each task or fix, create a relevant GitHub issue (`gh issue create`)
  unless one already exists. Use the existing labels (`bug`, `enhancement`,
  `documentation`, ...).
- Keep one open merge request from `development` to `main`. Its description
  lists every issue it resolves with closing keywords (`Closes #12`), and you
  update it as issues are added. Merging then closes them automatically.
- Kyle may create issues himself. Before updating the merge request, and
  whenever he says to merge or prepare a release, run
  `gh issue list --state open` and take his issues into account: work on them
  when asked, and add the ones the branch resolves to the merge request.
- Kyle sometimes revisits the same problem. Before creating a new issue,
  search open and closed issues (`gh issue list --state all --search "..."`).
  If a closed one is relevant, reopen it (`gh issue reopen`) and add a comment
  with what is new, instead of opening a duplicate. Keep the merge request's
  `Closes #N` list in step.
- Sometimes Kyle merges `development` without a PR for a specific issue. The
  closing keywords still do the job, so keep them current.

## NEWS.md

- Every NEWS entry is written in plain, lay language: short, simple, and about
  what changed for the user, not how the code works. No jargon, no internal
  function plumbing. One or two sentences per item.
- Every NEWS entry ends with a link to its GitHub issue, for example
  `([#17](https://github.com/KyleHaynes/gnafr/issues/17))`. Use the full URL,
  because a bare `#17` is not a link in a file. If the change has no issue,
  create one first.

## README

- Link to `NEWS.md` near the top of `README.md`. Record release changes in
  NEWS and use the README for usage and links to guides and reports.

## Versions

- Versions are date-based, using the merge date: `YYYY.MM.DD`
  (for example `2026.12.12`). Add a second part (`2026.12.12.1`) for a second
  release on the same day.
- Keep `DESCRIPTION` `Version:` and the `NEWS.md` heading in step with this.
  Until a merge date is known, keep NEWS under `# gnafr (unreleased)`, then set
  the version when Kyle says to merge.
- Past releases (`0.0.x`) keep their existing numbers.
