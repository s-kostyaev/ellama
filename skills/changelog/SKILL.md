---
name: changelog
description: Use this skill to generate changelog.
---

# Generating changelog

Inspect the commits since `main` with `git --no-pager log --reverse main..HEAD`.
Based on that log, write the changelog in Org-mode list format. Use Org inline
code (`~quoted-text~`) instead of Markdown backticks. End every changelog item
with a full stop. Give detailed descriptions for major changes and concise
descriptions for minor ones. Run the **humanize-writing** skill on the draft
before writing it to `NEWS.org`.

Check the previously released version with
`git --no-pager tag -l --points-at=main`. Choose the next semantic version based
on the scope of changes. If the version bump is ambiguous, ask the user which
version to use before editing files.

Prepend the new section to `NEWS.org` with the header:

* Version {version}

Place the changelog items immediately below the header and end the inserted
block with a single trailing newline.
Example:
```text
* Version {version}
- Some change description. Some additional information.
- Major change detailed description. This change improves ~ellama-something~.
  Some additional information.
- Third change description.
- Some fix in ~ellama-example-command~ description.
```

After updating `NEWS.org` and the version header in `ellama.el`, verify with
`make check-news` and `make check-elisp`, then commit the release changes with
the exact commit message `Bump version` and push the feature branch.
