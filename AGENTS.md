- Skills are authoritative reusable guidance, not content to copy into this file. Use the `sbta` `sbt-task` tool with command `extractSkillsJars` to extract the build's SkillsJars dependencies into `.kiro/skills/` (regenerated, gitignored, auto-discovered by Kiro). Read and follow every skill relevant to the task.

- For Scala 3 / ZIO implementation and review, follow the extracted `zen-of-scala` skill. For design principles, domain modeling, effects, and testing strategy, follow `zen-of-james`.

- Use the MCP server named `sbta` for ALL sbt interactions. Run commands/tasks through its `sbt-task` tool; use `list-tasks` to discover tasks/settings or get per-task help. Do not invoke `./sbta`, a shell, or a separate sbt client when the MCP tool is available. If the MCP server is unavailable, state that clearly; use a direct CLI fallback only when necessary and capture its output in `/tmp`.

- Run tests through `sbt-task` too. A failing `Test/testOnly <Spec>` or `testFull` response lists each failed test as `test FAILED: <Spec> / <test>` with its assertion message, so there's no need for `./sbta --client` to see why a test failed. sbt 2 caches passing tests: a `testOnly` that finishes in about a second may have run nothing; use `testFull` for a real run.

- Use `sbta` for Scala/classpath symbol work: `glob-search` to find/list symbols, `inspect` for members/signatures, and `symbol-location` for source locations. Prefer these over text search, dependency-jar inspection, or guessed APIs whenever the question is about Scala symbols.

- This project uses sbt-reload; its instructions are at https://github.com/jamesward/sbt-reload/blob/main/README.md. Check it with `sbt-task` command `Test/reloadStatus`. If running, pause it with `Test/reloadPause` before edits and resume with `Test/reloadResume` afterward. Use `Test/reloadOutput` to read the latest compile/run output from a dev sbt instance.

## Agent tooling

- Follow the `zen-of-projects` Skill (extract with `./sbta extractSkillsJars` into the gitignored `.kiro/skills/`); this file records only project-specific facts and exceptions.
- MCP server `sbta` (this build's `./sbta --mcp`, configured in `.mcp.json` and `.kiro/settings/mcp.json`, approved in `.claude/settings.json`): use it for all sbt work: `compile`, `test` (`full` for all), `run`, `check` after editing Scala 3 sources, `glob-search` / `inspect` / `symbol-location` for symbols, `sbt-task` for any other command. Its tools are deferred in Claude Code: load them with ToolSearch (search `sbta`). If it's unavailable, say so and use `./sbta <command>`. Logs: `project/target/sbta/mcp.log`.
- Maintenance routine: `.factory/MAINTENANCE.md` (weekly), following the `zen-of-projects` Skill.

## Project facts

- zio-git and zio-mavencentral can come from their checkouts (`../../zio-git`, `../../zio-mavencentral`): list them in the gitignored `.local-deps` (sbt-local-deps), and the build uses their source instead of the releases.
- Validation: `Test / compile`, `testFull`, then `stage` (one `sbt-task` call each; the chained `Test / compile; testFull; stage` was rejected as unparseable by `sbt-task`).
- Tests need Docker (Testcontainers; see "Docker for tests" in `zen-of-projects`) and `GITHUB_TOKEN`, plus unrestricted access to github.com and the Classic WebJar sources. In cloud sessions without these, `ClassicSpec`, `GitHubSpec`, `DeployWebJarSpec`, `WebJarCreatorSpec` and `DeploySpec` fail with 401/403/"Classic WebJar ... does not support this"; CI is the authority.

- Logs are one JSON object per line (`Logging`), with Heroku's `X-Request-ID` as `request_id` on every line of a request. heroku-ops alerts on `ERROR` lines, so take a failure's level from `FailureLog`: `WARN` for trouble elsewhere that passes by itself (429, 5xx, timeouts, a lost Redis connection) and for problems with the requested package, `ERROR` with the cause for what needs a person (a defect, a refused key, an answer we can't parse), `FATAL` for a Redis that doesn't answer at startup. A plain `Exception` counts as a problem with the package asked for; fail with a more specific type for anything else. This is separate from `DeployFailure.classify`, which decides the user's message and whether an issue is filed. Don't use `ignoreLogged` (it logs at `DEBUG`, which isn't shown), and don't raise the runtime's unhandled-error level: it also logs typed failures that are handled after a join.

- `com.jamesward:zio-http-guard` is held at 0.1.0: 0.3.0 removes `CrawlerLimiter` (webjars' `CrawlerLimits`, `Main`, `Deploy` and `WebJarsTestApp` use it) in favor of guard `Action.Bulkhead`s, a behavior change to flood handling that needs a human-reviewed migration.
