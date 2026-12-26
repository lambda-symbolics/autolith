# Repository Guidelines

## Purpose and Sources of Truth

Autolith is a live, self-modifying Common Lisp agent. This file contains the
repository engineering policy.

- Read `docs/clanker-guide.org` for setup, operation, and development commands.
- Read `docs/architecture.org` for runtime and source boundaries.
- Check tracked source and behavioral tests for implemented behavior.

Keep these responsibilities separate.

Core principles:

- Treat the live Lisp image as the primary runtime while keeping source
  sufficient for a clean rebuild.
- Prefer Common Lisp and focused CLOS protocols over generated scripts,
  parallel type dispatch, duplicated data structures, or overlapping public
  interfaces.
- Keep self-modification explicit, auditable, reconstructible, and confined to
  a small operation set.
- Preserve durable conversations, user state, working generations, and a
  pristine recovery path.
- Use process boundaries for reliability and accidental-damage containment,
  never as a hostile-code security claim.
- Keep platform-specific behavior behind narrow adapters.
- Treat migrations and compatibility readers as temporary release machinery.
  Give them an explicit removal boundary instead of accumulating them forever.

Do not leave TODOs, FIXMEs, stubs, placeholders, or knowingly partial
implementations. If a requirement is genuinely too broad or conflicts with
another requirement, stop and ask.

Develop for Linux x86-64, macOS arm64, and Windows x86-64 on SBCL. The
interface is a terminal with one primary agent. See the guide for installation
and platform support.
Use the exact SBCL version in `sbcl.version` for development and tests.
Do not add qualification gates for other SBCL versions.

Put host differences behind the platform protocol in `src/core/platform.lisp`.
Use one adapter per host family. Use `#+win32` only in those adapters, in
`autolith.asd` feature expressions, and in standalone scripts that run before
the system loads.

Use the fixture protocol in `tests/test-support.lisp` for checks that require
POSIX facilities. Record a skipped check if the host lacks the facility.
In source and tests, use:

- `platform-setenv` and `platform-unsetenv` to change the environment.
- `platform-truename` to resolve links.
- `platform-delete-directory-tree` to remove trees.
- The `:wildcard-file-names` fixture for names with pathname metacharacters or
  backslashes.

Avoid direct calls to `sb-posix`, `truename`, and
`uiop:delete-directory-tree`. On Windows, the Lisp and native environments
are separate. The standard `truename` does not resolve links, and read-only
files require special handling during deletion.

## Upstream References

If a change depends on established behavior in another agent, inspect a
current upstream checkout outside this Git worktree. Keep it read-only.
Record the repository URL and exact commit in the review notes. Refresh the
checkout before making claims about current behavior. Use upstream code as
research material, not as an Autolith dependency. Adapt only what is needed.

## Architectural Guardrails

- Keep the codebase small and prefer Common Lisp, ASDF, and UIOP for
  filesystem, process, networking, and build work.
- Do not generate ad hoc Python or shell files unless a non-Lisp dependency
  genuinely requires them.
- Keep the stable launcher, mutable active agent, disposable Lisp worker, and
  pristine recovery image as distinct components.
- All `lisp.*` operations run in a separate disposable SBCL worker. They do
  not share heap state with the active agent.
- `self.*` operations act on the active image. Normal `self.*` tools must not
  modify the stable launcher or pristine recovery artifacts.
- Treat process separation as an accidental-damage and reliability boundary,
  never as a security sandbox.
- Reject native tool paths covered by `*tool-path-blacklist*` before permission
  authorization, including in full-access sessions. Configure this process-wide
  policy in trusted `init.lisp`. It applies to path arguments, not arbitrary
  code. Authorize paths outside the workspace and source roots through
  `workspace-tool-path` and the `TOOL -- PATH` command request. Use
  `workspace-tool-confined-path` only for paths already authorized or for the
  command sandbox, which cannot run elsewhere.
- Keep provider authentication and transport behind a replaceable interface.
  Do not launch or bundle the Codex CLI to implement subscription access.
- Keep credentials out of saved cores, conversation files, and Git.
- Gray streams subclass and specialize the portable `trivial-gray-streams`
  classes and generic functions, never implementation-specific Gray packages
  such as `sb-gray`, so stream code moves into portable libraries unchanged.
- Pin runtime Git dependencies only in `qlfile`. Generate `qlfile.lock` with
  `./script/bootstrap`. Whenever the lock changes, run
  `sbcl --script script/lock-nix-sources.lisp`. It writes the Lisp dependency
  graph of the Nix package to `nix/sources.nix` from the qlot dists that
  bootstrap installs. Never edit a source, a hash or a dependency in Nix by
  hand. Nix evaluation fails while `nix/sources.nix` does not match the lock.
  Put only build settings that the graph cannot express, such as native
  libraries, in `releaseOverrides` in `nix/package.nix`.
- List development-only tools in `checks/qlfile` and
  `checks/autolith-check-tools.asd`. Install them through `./script/check`
  into the external Autolith cache. Make them available only to processes
  started by that script. Keep them out of the root qlfile, Nix package,
  bootstrap, and release archives.
- Leave cheque unpinned in the development-tool lock. Refresh it through
  `./script/check` at most hourly. Pin every other development tool.
- `VERSION` is the single release-version source. ASDF, runtime reporting, and
  Nix derive their versions from it. For a release, update that file and add
  the release notes.
- Keep tracked source sufficient for clean rebuilds. Use saved cores to
  preserve exact working live states.
- Start fresh Autolith processes from a saved core with matching source
  provenance. This includes pristine workers and test children. Load FASLs
  only if no matching core exists. Do not load the whole system separately in
  every child.
- Operate on Lisp forms for durable source edits. Do not use blind regular
  expression replacement of source code.

For a durable live mutation, preserve the specified order:

1. Journal the intended mutation.
2. Compile and install it in the active image.
3. Run relevant checks.
4. Publish the complete reconstructible state as an immutable private image
   commit. Probe the replay script in a clean process. Retain the commit in
   private Git history.
5. Atomically select the private commit and mark the journal entry durable.

Persist durable live mutations in private replay scripts, separately from the
tracked repository. Do not patch tracked source through durable live
mutations. Load selected private replay scripts after the tracked system.
Use ordinary workspace tools for repository development, including changes
to the launcher and recovery sources.

Store conversations and mutation journals as append-only sequences of
readable top-level forms. Bind `*read-eval*` to `nil` when reading persisted
conversation data. Keep that data portable. Tolerate an incomplete final form
after a crash. Publish checkpoints and manifests atomically. Keep recovery
possible without loading a damaged active core.

## Package Policy

Use one project package, `#:autolith`. Keep all project source and tests in
that package unless the user changes this policy. Split components into
focused files.

- Define the package once and use `(in-package #:autolith)` in project source.
- `:use` only `#:cl`.
- Import individual third-party symbols with `:import-from`; do not wholesale
  `:use` third-party packages.
- Do not introduce packages merely to express internal architecture. Express
  those boundaries with files, functions, CLOS protocols, and clear naming.

## Code Organization

- Keep boot files limited to startup, shutdown, configuration, and component
  wiring. Put substantive behavior in focused implementation files.
- Split code by coherent responsibility. Do not create `misc`, `helpers`, or
  a growing multi-purpose `util` dumping ground.
- Keep utility files single-purpose.
- Preserve public entry points when splitting code, and move one coherent
  concern at a time.
- Group definitions by functionality, not alphabetically.
- Within a file, prefer this definition order:
  1. Types and classes.
  2. Generic functions.
  3. Methods.
  4. Public functions.
  5. Private functions.
  6. Conditions.

Prefer simple, established, readable solutions. Keep business logic above
low-level mechanics. Prefer small, documented functions even if a helper is
used only once. Use CLOS if it provides a useful semantic protocol instead
of repeating type or state dispatch in `cond` trees.

## Common Lisp Style

### Naming

- Use kebab-case symbols without abbreviations.
- Do not use `defconstant` or `define-constant`.
- Use `defparameter` for reloadable policy and defaults.
- Use `defvar` only for state or identity intended to survive reload.
- Special variables use surrounding asterisks, for example `*active-image*`.
- Functions use clear, entity-prefixed names where an entity exists, for
  example `generation-find` and `conversation-append-record`.
- Internal functions use a double hyphen after the entity or subsystem name,
  for example `generation--validate-manifest`.
- Predicates use a `-p` suffix.
- Conversion functions use `->`, for example `record->message`.
- Classes are singular lowercase names. Accessors are prefixed with the
  entity name.
- Functions and methods with four or more parameters use keyword arguments.
  Do not introduce new positional lambda lists with four or more parameters.
- Prefer `first` and `rest` over `car` and `cdr` in application code.
- Quote keywords used as data. If a keyword value directly follows a
  keyword-argument name, quote the value, for example `:status ':durable`.
  This applies to calls, evaluated plists, and `defclass` `:initform` values.
  Leave keywords unquoted in unevaluated syntax:
  - `defclass` `:initarg` names.
  - `case` clause keys and `member` type specifiers.
  - Quoted configuration data.
  - Macro metadata that is quoted by the macro.

### Types and Documentation

- Declare function types with the `->` notation imported from Serapeum:

  ```lisp
  (-> generation-find (string) (option generation))
  ```

  Declare each function once, directly before the definition. Do not put
  `->` declarations on generic functions. Document their behavior in the
  generic function and specialize their methods.

- Keep reusable custom types in one coherent location.
- Do not define weak aliases that merely expand to `list` or another generic
  type. Validate structured types with `(satisfies predicate)` or a stronger
  type expression.
- Give functions and macros documentation strings. Give classes, slots,
  generic functions, and conditions documentation in their supported
  documentation locations.
- Use this comment hierarchy:

  ```lisp
  ;;;; -- Major Section --
  ;;; Minor section
  ;; Regular comment
  ; Inline comment, rarely
  ```

### Formatting

Use two-space indentation. Align class slot options, `let` bindings, and
keyword arguments in multi-line calls.

```lisp
(let* ((manifest-path (generation-manifest-path generation))
       (core-path     (generation-core-path generation))
       (commit        (generation-commit generation)))
  (generation-validate :manifest-path manifest-path
                       :core-path     core-path
                       :commit        commit))
```

- Put one blank line between definitions and two blank lines between major
  sections.
- Leave no trailing whitespace.
- Put a conditional clause body on the line after the test, even for `nil`.
- In `labels`, leave a blank line between local function definitions.
- A literal percent sign in a `format` control string is `%`, not `%%`.
  Common Lisp `format` directives begin with `~`.

### Command notation

Document Autolith commands in canonical Common Lisp form, such as `(status)` or
`(settings :turn-timestamps-p t)`. Use these same forms at the prompt.

### Conditions, Restarts, and Returns

- Define domain-specific conditions with structured data, documentation, and
  helpful report functions. Do not use raw error strings where callers need
  to distinguish or recover from failures.
- Use `handler-case` for expected failures and establish useful restarts where
  practical.
- Keep the condition and restart model explicit at component boundaries,
  especially in mutation, provider, checkpoint, and recovery code.
- Guard LLM-assisted condition handling against recursion. A serious failure
  while that path is already handling a condition is fatal.
- Use `(block nil ... (return ...))` for clear early returns.
- Boolean functions return exactly `t` or `nil`.
- Use explicit `values` forms for intentional multiple-value returns and
  document those values.

### Macros and Dependencies

- Prefer functions to macros if functions suffice.
- Name context and resource macros with a `with-` prefix.
- Prevent variable capture with gensyms or deliberate block names, and
  document expansion and evaluation behavior.
- Use anaphoric forms if they materially improve readability. Ask before
  adding an anaphora dependency.

## Quality and Testing

- Implement complete behavior, including the difficult failure paths. Do not
  substitute a cheap approximation for a specified invariant.
- Add or extend tests for changed behavior that lacks useful coverage. Prefer
  existing cases to additional regression tests. Cover state transitions,
  persistence, recovery, serialization, and external boundaries where relevant.
  Avoid tests of wording, incidental source shape, private implementation
  details, or the absence of removed code.
- Prefer table-driven cases for families of literal inputs and expected outputs.
- Give each contract one primary test at the strongest executable boundary.
  Add another layer only for a distinct transport, lifecycle, storage, or
  platform risk.
- Exercise operation lookup, completion, and invocation instead of copying
  command/tool name inventories. Only retain aggregate test runners if scripts
  or documented entry points call them.
- Test expected failures as well as successful paths.
- Run only the minimum targeted checks needed for changed behavior before
  committing. During an integration batch, defer full and source-only
  repository checks until the user says the batch is finished.
  Documentation-only changes need no full check.
- Use the documented check entry points. Keep the commands in the
  [guide](docs/clanker-guide.org#source-development) current.
- Do not commit with known failing relevant checks. Report the exact failure
  if the environment prevents a check.
- Register zero-argument test functions with `define-test-suite` in
  `tests/test-suites.lisp`. Use FiveAM assertions or `test-assert`.
- Use `with-test-configuration` for fresh test configuration and temporary
  roots. Use `with-test-environment` for reversible environment bindings.
  Use `test-call-with-function-replacements` for scoped function replacement.
- Run tests that mutate global functions or the environment in separate
  processes, not parallel threads.
- Remove test configuration directories on exit. Remove directories left by
  crashed workers only after their process groups have stopped.
- Treat unsuppressed compiler warnings, including style warnings, as check
  failures. Document deliberate suppressions and their reasons at the source
  location.
- Keep Lisp files at a fixed point of the paren mode in parinfer-rust. Apply
  the Mallet rules in the `lambda-symbolics` preset in cheque.
- Limit mechanical layout repairs to whitespace outside string literals.
  Review repairs as source changes.
- Fix checker behavior in cheque, not in this repository. Document deliberate
  Mallet exceptions in place with a suppression and the reason.

## Release Completion

- Record the candidate commit, required gates, explicit waivers, publication steps,
  and responsible primary agent before release verification. Derive the gates
  from user instructions and existing repository policy.
- Publish when those gates pass. Do not silently add blocking requirements. Add a
  blocker only when the user requests it, evidence demonstrates a candidate
  defect, or a required gate cannot establish its prescribed claim. Explain the
  evidence and its effect on publication.
- A failure in a new diagnostic harness does not by itself establish a product
  defect. Keep supplementary harness development and reviews outside the release
  critical path after the required gates pass. Obtain user approval before
  delaying publication for a broader investigation.
- Reuse accepted results for the same candidate and relevant inputs. Rerun only
  the gates that changed inputs invalidate. Documentation-only follow-up work
  does not require another full release check.
- The primary agent owns completion. Run independent corrections in parallel.
  Do not leave authors idle while review findings are consolidated. Send
  consolidated actionable milestones instead of per-finding review chatter.
- Complete the version, notes, immutable lightweight tag, and GitHub Release.
  Trust automated packaging and deployment after publication unless the user
  requests further verification. Preserve deferred investigations without
  describing their unperformed checks as passed.

The incident record in `docs/release-0.80.0-incident.org` explains these rules.

## Commit Policy

- Do not post GitHub issue/PR comments or textual reviews in the user's name
  without explicit authorization for that publication. A request to fix,
  review, merge, close or release does not authorize a comment. Keep findings
  in the conversation. Do not edit or delete existing comments unless asked.
- Use an imperative commit title shorter than 72 characters. Include no body
  or attribution trailers.
- Put ticket references in parentheses at the end of the title, for example
  `Fix channel startup (AUTO-cecb)`.
- Keep each commit small and focused on one issue. For broad work, make a
  sequence of independently reviewable changes.
- Keep unrelated cleanup, refactoring, and formatting out of behavior changes.
- Rebase instead of merging.

## Prose

These rules apply to docstrings, comments, documentation, commit titles and
user-facing text.

- Write full sentences with a subject and a verb. Keep small words such as
  "that", "which", "of", "by", and "because". Use verbs instead of noun stacks.
- Put one fact in a sentence. Start with what the reader already knows and end
  with the new information.
- State relationships directly, for example "used to validate" or
  "associated with". Use common names instead of descriptive substitutes.
- Avoid possessives for things. Write "the configured value of the bound".
- Replace trailing participial clauses with a new sentence or a clause with a
  subject and a verb.
- Describe objects and results directly. Do not give them human intentions or
  abilities. A report contains a position. It does not know or refuse anything.
- Use the same plain word for the same thing. Leave out decorative adjectives
  and adverbs.
- To shorten text, say fewer things. Keep the words needed for clear grammar.
- Use plural nouns for general statements about kinds of things. Keep the
  singular for the particular object under discussion.
- Use "if" for conditions and "when" for time. Put "only" before the verb.
- Keep the subject and verb clear if a word can be either a noun or a verb.
- Describe the behavior, parameters, and return values in docstrings. Put
  caller-specific timing, order, and rationale at the call site. Use "Test that"
  in test docstrings.
- Split independent statements into sentences instead of joining them with a
  semicolon. Use lists for multiple items and numbered lists for ordered steps.
- Do not use em dashes in comments, documentation, commit messages, or
  user-facing text.
