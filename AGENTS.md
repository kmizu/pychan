# Repository Guidelines

This guide keeps contributions to pychan consistent, predictable, and maintainable. Prefer small, composable changes over sweeping rewrites and document any assumptions that affect downstream users.

## Project Structure & Module Organization
- Keep library code under `src/pychan/`; aggregate public interfaces in `src/pychan/__init__.py`.
- Tests live in `tests/` mirroring package paths; shared fixtures belong in `tests/fixtures/`.
- CLI samples or notebooks go to `examples/`; generated or large data should sit in `data/` and be gitignored.
- Repository-level config files (`pyproject.toml`, `.env.example`, `ruff.toml`) stay at the root for discoverability.

## Build, Test, and Development Commands
- `python -m venv .venv && source .venv/bin/activate` to create an isolated environment.
- `pip install -e .[dev]` installs the package with developer extras once `pyproject.toml` defines them.
- `pytest` runs the suite; add `-k "pattern"` or `-m "marker"` to focus or slice tests.
- `python -m build` produces source/wheel artifacts after metadata is defined; inspect `dist/` outputs before publishing.
- `sbt test` runs Scala tests for the transpiler; prefer running this before opening a PR or pushing changes.

## Coding Style & Naming Conventions
- Target Python 3.11+; follow PEP 8 with 4-space indents and an 88-character soft wrap.
- Use snake_case for functions/variables, PascalCase for classes, and explicit module names that match their responsibility.
- Run `ruff check .` and `ruff format .` (configured in `pyproject.toml`) before opening a PR.
- Keep docstrings in imperative mood; type-hint public interfaces and prefer dataclasses for structured data.

## Testing Guidelines
- Name test files `test_*.py` and mirror the `src/` layout so imports stay predictable.
- Keep tests fast and deterministic; use pytest fixtures for setup/teardown and avoid network or clock dependence unless explicitly marked.
- Aim for >85% coverage on new/changed code; every bug fix should ship with a regression test.

## Commit & Pull Request Guidelines
- Write imperative, present-tense commit subjects (e.g., `Add parser for channel config`); include a brief body for rationale or side-effects.
- Reference issues in commit bodies or PR descriptions via `Closes #id` when relevant.
- PRs should summarize behavior changes, tests run, and edge cases checked; attach screenshots for any CLI/UX output changes.
- Keep diffs focused; split refactors from features into separate commits or PRs to simplify review.

## Security & Configuration Tips
- Never commit secrets; load runtime settings from `.env` and provide sanitized defaults in `.env.example`.
- Pin dependencies where possible and review transitive upgrades; document new dependencies and their purpose in the PR.
- Prefer least-privilege defaults; avoid opening broad filesystem/network permissions in examples or tests.
