# Constraints

- Preserve the existing static website structure unless the user explicitly asks for a redesign, migration, or build-system change.
- Keep edits scoped to the requested task and avoid broad formatting churn in legacy HTML, CSS, CSV, R, or SVG files.
- Work through substantive review and revision collaboratively in small steps. When resuming an earlier review, share the recovered status and agree on the first change. Show each draft or focused change early and pause for the user's feedback before expanding it or moving to the next finding.
- **Cart-pole audience.** Write for a bright, motivated sixth-form maths student. Assume basic algebra, calculus, trigonometry, and summation notation. Explain the mechanics the derivation relies on as it comes up, including the relevant Newton’s laws.
- **Cart-pole voice.** Use direct, adult prose in the style of the paper. Prefer ordinary words where they’re precise. Use standard technical terms where they help, and explain them when the reader first needs them. Consider “therefore” or “thus” for a deduction where either reads naturally.
- **Cart-pole examples.** Use an example when it helps the reader understand a new idea. Keep it as simple as the idea allows. Two opposing forces are enough to explain net force. The door example earns its place because it helps the reader see why distance from the hinge matters.
- **Cart-pole length.** Prefer concise descriptions, especially in notation tables. Give unfamiliar mechanics and non-obvious derivation steps enough space for the intended reader to follow them. Cut repetition and keep optional detail easy to skip. A long paper is fine when the detail helps the reader follow the reasoning.
- Treat real pre-existing dirty worktree changes as user-owned. In this repo, line-ending-only status noise can appear for tracked website files; confirm with `git diff --ignore-space-at-eol` before treating it as content change.
- Prefer project-local memory updates in `memory/` for durable context discovered during work.
- Verify time-sensitive or externally dependent claims before updating public content or making recommendations.
