# sbta

An sbt launcher with an MCP server. It needs no plugin and works with sbt 1.4+ and 2.x
builds.

## Agent setup

Paste this into your coding agent, in the root of your sbt project:

```text
Set up sbta (https://github.com/jamesward/sbta) in this sbt project, so you can drive the
build through its MCP server:

1. Download the launcher scripts into the project root and make the Unix one executable:
     curl -fsSL -o sbta https://github.com/jamesward/sbta/releases/latest/download/sbta
     curl -fsSL -o sbta.bat https://github.com/jamesward/sbta/releases/latest/download/sbta.bat
     chmod +x sbta
   (`./sbta` is sbt: an existing `./sbt` can stay, and works as before.)
2. Register the MCP server for the agent you are, choosing kiro, claude or cursor
   (separate several with commas or spaces):
     ./sbta --mcp --setup <client>
   It adds an `sbta` server (`./sbta --mcp`) to the project's MCP config and keeps
   any other servers there.
3. Add the "Build, Test & Dev Workflow" guidance it prints to the project's AGENTS.md
   (create the file if missing; merge it with an existing section of that name).
4. Tell me which files you added or changed, that they should be committed, and that
   I need to restart or reconnect you (the MCP client) to load the `sbta` server.
   The MCP server needs macOS or Linux (not Windows yet).
```

## Usage

- `./sbta <args>` is sbt: the same options, `.sbtopts`/`.jvmopts`, sbtn for sbt 2, and
  sbt's own launcher (embedded, running in the sbta JVM). `./sbta` alone is sbt's shell.
- `./sbta --mcp` is an MCP stdio server for the build, a client of sbt's own server
  (like `sbtn`): it starts sbt (`./sbta --client`) when it isn't running, and sbt keeps
  running after it, shared with your own `./sbta` commands.

## Install

The `sbta` and `sbta.bat` scripts are sbt's own `sbt` and `sbt.bat`, changed only to
download and run the sbta jar of their version (from its
[GitHub release](https://github.com/jamesward/sbta/releases), checked against its
`.sha1`) instead of sbt's launcher, and to run `--mcp` in the JVM. Download them from a
release and commit them to the build, like `./sbt`. The jar needs JDK 17+.
`$SBTA_RELEASES_URL` replaces `https://github.com/jamesward/sbta/releases/download`
(for a mirror with the same `v<version>/sbta-<version>.jar` layout).

## Updates

The scripts pin their sbta version, so updating is a change to commit:
`./sbta --update` replaces `sbta` and `sbta.bat` with the newest release's (or
`./sbta --update <version>`), checked against the release's `SHA256SUMS`.

sbta checks GitHub for the newest release (semver, releases only; where the GitHub API
is blocked, the version the latest release's `sbta` script pins) at most once a day,
in the background, and says when there's a newer one: on stderr when you run `./sbta`,
and over MCP in the server's instructions and as a note on every tool result, for the
agent to pass on (it can update with the `update-sbta` tool). `--no-update-notice`
(an `--mcp` option) drops the note from tool results; `SBTA_NO_UPDATE_NOTICE=1` turns
the notices off, and `SBTA_NO_UPDATE_CHECK=1` (or `CI=true`) the check.

## MCP

`./sbta --mcp --setup kiro|claude|cursor` writes this (as the agent setup does), into
`.kiro/settings/mcp.json`, `.mcp.json` (and approves it in `.claude/settings.json`), or
`.cursor/mcp.json`:

```json
{
  "mcpServers": {
    "sbta": {
      "type": "stdio",
      "command": "./sbta",
      "args": ["--mcp"],
      "timeout": 1800000
    }
  }
}
```

The `.claude/settings.json` entry has Claude Code start the server without asking.
To keep sbta out of a project's files, `./sbta --mcp --setup print` prints the entry
instead, with the script's absolute path and `--project-dir=<build root>`, so the client
can start it from any directory (the scripts can then live outside the build).

Clients start project servers in the project's root directory; elsewhere, add
`--project-dir=<build root>`.

The server logs what it does to `project/target/sbta/mcp.log`: starting sbt, and each
sbt command it runs, queued behind another, still running (every minute, with its
latest output line) or cancelled (with its last output), and how the server ended:
stdin closed, a signal (`SIGTERM`, `SIGINT`, `SIGHUP`) or a failure. Each line has the
server's pid (`sbta[<pid>]:`), which tells apart two servers sharing the log. A log
that just stops means the server got `SIGKILL` or crashed. sbt's startup output is in
`boot.log` next to it.

| Tool | What it does |
|---|---|
| `compile` | Compile (`configuration`: `compile`/`test`); errors and warnings as `{severity, file, line, column, message}` |
| `test` | Run tests (`tests` for classes or globs, `full`, `frameworkArgs`); counts and each failure's suite, test and message |
| `run` | Run a main class with `args`; returns the program's output |
| `run-background`, `jobs`, `stop-job` | Start a main class (a server) in the background, returning once its output matches `ready`; list the jobs with their output; stop one (all stop when the MCP server exits) |
| `clean`, `publish-local` | Delete build outputs; publish locally (returns the coordinates) |
| `projects` | Projects: ids, base directories, versions, Scala version, aggregation, `dependsOn` |
| `test-names`, `main-classes` | Test classes and main classes per project |
| `dependencies` | Declared, resolved (direct/transitive) and evicted library dependencies |
| `show` | A setting's value (as JSON when sbt can write it), or a task's result |
| `sbt-task`, `list-tasks` | Run any sbt command line; list the tasks |
| `check` | Type-check Scala 3 files without compiling, with the module's own compiler (warm, in sbta), never waiting behind sbt |
| `glob-search`, `inspect`, `symbol-location`, `get-symbol-source`, `get-usages` | Scala 3 symbols from TASTy (3.3–3.10): search (a name or a glob such as `*Version*`, optionally qualified as `com.example.Api.Version*`; a dependency's package with `inPackage`; `kinds` such as `["class","trait"]`), members as Scala signatures, source location, a definition's source (with its doc comment), and references in the build's main and test code (calls, also through an override; types written in the source; patterns; imports inside a class or object; not calls to `inline` methods). A class, trait or object, also one nested in an object, with its companion's members (`Foo$` for the companion alone); a type (such as an opaque type) or member inside an object, e.g. `com.example.Api.Version`; or a package, with its top-level definitions |
| `update-sbta` | Update the build's `sbta` and `sbta.bat` to the newest (or a given) release |

The build tools, `sbt-task` and `list-tasks` take `build` to run in another sbt build
(its directory, e.g. `../my-library`), whose sbt server is started when needed. Their
results show a short output whole, and a longer one's warnings, errors and last 30
lines, or the lines matching `logFilter`, a regular expression; the whole output is
saved under `project/target/sbta/logs/`, and the result names the file. Their
`environment` gives sbt system properties (set in its JVM, then the build reloads) and
environment variables (sbt restarts with them), which stay for later calls. `sbt-task`
also takes system properties at the start of its command, as `./sbta` does
(`-Dnative=false "Test / compile; testFull"`, and `-Dkey` for the empty string): they're
set as `environment.systemProperties` would set them, and for the same key
`environment.systemProperties` wins. Other launcher options (`-J…`, `--mem`) are refused
with an error, as the running sbt can't take them.

Plus the [javadocs.dev](https://www.javadocs.dev/mcp) tools, proxied. Commands run on
sbt's command loop one at a time, shared with any other sbt client; cancelling a call
cancels its command.

For a client that supports MCP tasks (`io.modelcontextprotocol/tasks` on protocol
2026-07-28, such as the Claude Code CLI), a tool that runs an sbt command and is still
running after 10 seconds continues as a task: the client follows it in the background
while the agent keeps working (`check` doesn't wait for sbt), and its status shows the
command, the elapsed time and the latest output line. The client is asked to poll it
every second at first, then 20% less often each poll, up to every 30 seconds. Stopping the task cancels the
sbt command. Quicker calls, and every call from other clients, are answered as before.
Tasks live in the `./sbta --mcp` process, so they end when the client stops it.

### Skills

The agent skills a build declares with
[sbt-skillsjars](https://github.com/skillsjars/skillsjars-sbt-plugin) 0.1.0 or later
(`% Skills` dependencies, or whatever each project's `skillsJarsConfigurations` scans,
in every project of every build) are served through the
[MCP Skills extension](https://modelcontextprotocol.io/extensions/skills/overview), one
SkillsJar per module at its highest revision. SkillsJars that are only on a program's
classpath aren't served. The server's instructions tell a client that declared the
extension that the skills come over MCP, and any other client to extract them with
`extractSkillsJars <dir>`.

Options (also in `./sbta --help`): `--project-dir=<dir>` (the scripts then run sbta in
`<dir>`, with its `.sbtopts` and `.jvmopts`), `--start=eager|lazy|never` (start sbt right
away, on the first call that needs it, or never), `--docs-url=<url>|none`,
`--setup <clients>`, `--setup print`, `--no-update-notice`. sbta's own JVM is sized like sbt's: `--mem`,
`-J<option>`, `.jvmopts` or `JAVA_OPTS`. With `--start=never`, an `environment` that would
need sbt restarted is refused. Logs: `project/target/sbta/mcp.log` and
`project/target/sbta/boot.log`; each command's whole output goes to
`project/target/sbta/logs/` when it ends, kept for a day (or as the newest 30).

`--mcp` needs Unix domain sockets: not on Windows yet (sbt's server is a named pipe
there). Everything else works on Windows with `sbta.bat`.

## Security

sbta connects only to sbt's own server socket, which only your user can open. The
tools run arbitrary build code (`sbt-task`, `run`, `show`). The docs proxy makes
outbound requests to javadocs.dev; `--docs-url=none` turns it off. The daily update
check calls the GitHub API (`api.github.com`), or else downloads the latest release's
`sbta` script from `github.com`; `SBTA_NO_UPDATE_CHECK=1` turns it off.

## Development

See [DEV.md](DEV.md).

## License

Apache-2.0
