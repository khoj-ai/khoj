# Contributing to Khoj

Khoj is in **maintenance mode** — only bug fixes and targeted, high-value feature requests are being entertained. To respect everyone's time, we follow a lightweight, triage-first process. Please read this before opening a pull request.

## Contribution Process

**Work from a triaged issue — do not open a pull request without an approved issue.**

1. **Find or open an issue.** Use the [issue templates](https://github.com/khoj-ai/khoj/issues/new/choose) — Bug Report, Feature Request, or Question. For usage and setup questions, use the **Question** template, [GitHub Discussions](https://github.com/khoj-ai/khoj/discussions), or [Discord](https://discord.gg/BDgyabRM6e).
2. **Wait for triage.** Every new bug or feature issue starts with the `triage` label. A maintainer reviews each issue and either **accepts it** (removes the `triage` label) or **declines it** (closes the issue). An open issue with no `triage` label is accepted and ready to work on.
3. **Open a pull request** linking the triaged issue with a GitHub closing keyword (`Closes #123`, `Fixes #123`, or `Resolves #123`) in the PR description. First PR wins — *unless the issue is assigned to someone*, in which case it is reserved for them. Comment on the issue to say you are working on it so effort is not duplicated.

> **Pull requests that do not link an open, triaged (no `triage` label), unassigned issue are automatically closed.** This isn't about gatekeeping — it avoids you investing hours in a change we can't accept and keeps review bandwidth focused on approved work.

Good places to start are open issues labelled [`good first issue`](https://github.com/khoj-ai/khoj/labels/good%20first%20issue) or [`help wanted`](https://github.com/khoj-ai/khoj/labels/help%20wanted) (without the `triage` label) — comment to claim one first.

### What we tend to accept

- Bug fixes for real issues encountered while using Khoj, with a clear reproduction.
- Changes that resolve a triaged, accepted issue.
- Focused PRs that do one thing well, with tests for behavior changes.
- Clear documentation updates and visual explanations (screenshots/diagrams) where helpful.

### What tends to get declined

- Unsolicited PRs with no prior triaged issue.
- Speculative issues or drive-by PRs from automated code scanning or static source reading without real user impact.
- Sweeping refactors, formatting-only changes, or dependency bumps without a motivating issue.
- Changes that expand scope beyond the linked issue.

## Development Setup

See the full [Development Guide](https://docs.khoj.dev/contributing/development) for OS-specific Postgres, Windows, and client setup instructions. The quick path:

```bash
git clone https://github.com/khoj-ai/khoj.git && cd khoj
uv sync --all-extras
```

1. Ensure Postgres with `pgvector` is running and create a `khoj` database (`createdb khoj -U postgres --password`).
2. Build the web frontend assets:
   ```bash
   cd src/interface/web
   bun install
   bun export
   ```
3. Run the server:
   ```bash
   khoj -vv
   ```

Or run the full stack with Docker Compose (`docker compose up -d`).

## Testing and Validation

Run tests and checks before opening a PR:

```bash
python -m pytest
mypy
ruff check
```

To install local git hooks and run pre-commit checks:

```bash
./scripts/dev_setup.sh
pre-commit run --hook-stage manual --all
```

### Guidelines

- Keep changes focused on the linked issue.
- Reuse existing helpers and follow surrounding code style.
- Add or update tests under `tests/` for important behavior changes.
- For web UI changes, run `bun export` in `src/interface/web/` and verify against `http://localhost:42110`.

## Project Structure

```
src/
├── khoj/
│   ├── database/     # Django ORM models, migrations, adapters, admin
│   ├── routers/      # FastAPI API endpoints
│   └── processor/    # Chat providers, tools, embeddings, content indexing
└── interface/
    ├── web/          # Next.js web application
    ├── desktop/      # Electron desktop app
    ├── obsidian/     # Obsidian plugin
    └── emacs/        # Emacs package (khoj.el)
tests/                # Pytest test suite
documentation/        # Docusaurus docs site (docs.khoj.dev)
```
