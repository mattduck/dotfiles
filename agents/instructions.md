# Plan files

- When I ask for a plan, write it to a Markdown file in `.agent-plans/`
  at the root of the current repository, creating the directory if needed.
- Name plan files with a date prefix, `YYYY-MM-DD-my-name.md`, so they
  sort chronologically.
- `.agent-plans/` is in my global gitignore. Don't commit plan files
  unless I ask; when I do, use `git add -f`.
- If the project already has an obvious plans directory other than
  `.agent-plans/`, use that instead, and follow any existing conventions
  or patterns in that project for committing plans.
