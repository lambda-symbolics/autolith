#+SUBTITLE: The self-modifying Common Lisp neurosymbolic agent
#+STARTUP: content

#+ATTR_HTML: :alt Autolith by Lambda Symbolics
[[file:docs/autolith-banner.png]]

[[file:LICENSE][https://img.shields.io/badge/license-ISC-42b28a.svg]]
[[https://autolith.rocks][https://img.shields.io/badge/web-autolith.rocks-42b28a.svg]]
[[https://lambda-symbolics.com/autolith/docs][https://img.shields.io/badge/docs-guide-42b28a.svg]]
[[https://zulip.lambda-symbolics.com][https://img.shields.io/badge/chat-Zulip-42b28a.svg]]
[[https://fossil.lambda-symbolics.com][https://img.shields.io/badge/bugs-Fossil-42b28a.svg]]
[[https://ko-fi.com/lambdasymbolics][https://img.shields.io/badge/support-Ko--Fi-42b28a.svg]]

Autolith (or AL), is an agent plopped into a live [[https://en.wikipedia.org/wiki/Common_Lisp][Common Lisp]] image:

- *Live self-modification:* Inspect, modify, and extend its own code and running state,
  with checkpointing and recovery mechanisms to survive failed modifications.
- *Symbolic reasoning and memory:* Retain knowledge, derive facts, and minimize
  unnecessary LLM involvement through persistent memory, symbolic inference, and compaction.
- *Large-scale data processing:* Use [[https://arxiv.org/abs/2512.24601][Recursive Language Models (RLM)]] to process
  enormous amounts of information without flooding its context window.
- *Multi-agent coordination:* Coordinate self-organizing councils and hierarchies
  of persistent agents through a /World of Channels/, with different models and reasoning efforts.
- *Long-horizon autonomy:* Pursue goals autonomously, with explicit verification
  criteria, scheduled continuations, and persistent plans.
- *Extensibility:* Extend its capabilities through tools, skills, [[https://modelcontextprotocol.io/][MCP]] servers, and direct integration with editors and other software.

This lets Autolith adapt to the user's preferences and the demands of the task,
making it particularly suited for long-horizon work. Channels should be reused
across tasks, retaining their accumulated context and state.

Autolith emphasizes good ergonomics, good visuals, full [[https://en.wikipedia.org/wiki/Freedesktop.org][XDG standard]]
compliance, and minimal intrusiveness.

Its architecture is somewhere between [[https://www.gnu.org/software/emacs/][Emacs]] and a [[https://en.wikipedia.org/wiki/Lisp_machine][Lisp Machine]]. Autolith is
a full kitchen-sink Common Lisp runtime, and there is no difference between
Lisp evaluation, tool calls, and commands. Your prompt input is a [[https://en.wikipedia.org/wiki/Read%E2%80%93eval%E2%80%93print_loop][REPL]] with
syntactic sugar. *You don't need to know Lisp.*

Autolith supports the following platforms
- Linux (x86_64 + aarch64)
- MacOS (x86_64 + aarch64)
- FreeBSD (x86_64)
- NetBSD (x86_64)
- OpenBSD (x86_64)
- Windows (x86_64)

Join us to discuss Autolith on the [[https://zulip.lambda-symbolics.com][Lambda Symbolics Zulip]],
and report bugs in the[[https://fossil.lambda-symbolics.com][Fossil bug tracker]].

Support us using Ko-Fi at [[https://ko-fi.com/lambdasymbolics]].

*Paid setup and support for teams.* Lambda Symbolics OÜ can set up and
customize Autolith for your usecase. We also offer ongoing support on retainer.
Email Lukáš at [[mailto:lukas@lambda-symbolics.com][lukas@lambda-symbolics.com]].

* Sections

- [[file:docs/architecture.org][Architecture]]
- [[file:docs/skills.org][Skills]]
- [[file:docs/mcp.org][MCP]]
- [[file:docs/rlm.org][RLM]]
- [[file:AGENTS.md][Contributor rules]]
- [[https://github.com/chakanysystems/autolith-remote][Autolith Remote]]

* Install

Standalone binary releases are available for Linux, MacOS, the BSDs and Windows.
Nix packages are also available and, for many, preferred.

On Linux, MacOS and the BSDs, the curl-into-sh installer installs or updates the
packaged release for your platform. Inspect the
[[https://sh.lambda-symbolics.com/autolith][installer script]] before piping it into a shell, or trust us with your life,
hehe.

Good systems:
#+BEGIN_SRC sh
curl -fsSL https://sh.lambda-symbolics.com/autolith | sh
#+END_SRC


Windows:
#+BEGIN_SRC sh
irm https://sh.lambda-symbolics.com/autolith.ps1 | iex
#+END_SRC

Best systems:

#+BEGIN_SRC sh
nix run github:lambda-symbolics/autolith
#+END_SRC

To build from a source checkout, follow the
[[file:docs/clanker-guide.org::*Source checkout][Source checkout]] instructions.

Authenticate providers:

#+BEGIN_SRC sh
autolith auth chatgpt
autolith auth copilot
autolith auth grok
autolith auth nous
autolith auth anthropic
autolith auth opencode
autolith auth openrouter
autolith auth mistral
autolith auth vertex-gemini
autolith auth vertex-anthropic
#+END_SRC

For Vertex AI, first run =gcloud auth application-default login= and set
=GOOGLE_CLOUD_PROJECT= to your project ID. See the [[file:docs/clanker-guide.org][guide]] for setup details.

Then start Autolith:

#+BEGIN_SRC sh
autolith
#+END_SRC

* Update
If you want to pull an update, you can do so easily:

#+BEGIN_SRC lisp
(update)
#+END_SRC

Or do *autolith update* in your shell.

* Supporters
[[file:docs/manic-systems-logo.svg]]

[[https://manic.systems][Manic Systems]] and [[https://github.com/amaanq][@amaanq]] for providing us with CI runners

* Friends of Autolith
| [[https://github.com/yogthos/samizdat/][samizdat]]       | [[https://github.com/browep/cl-sm-harness][sm-harness]]  |
| [[https://github.com/kleisli-io/kli][kli]]            | [[https://pricklypear.rocks/][pricklypear]] |
| [[https://github.com/DeadMeme5441/fractal-engine][fractal-engine]] | [[https://github.com/sm-th/oh-my-lisp][oh-my-lisp]]  |
| [[https://github.com/ghuntley/jiti][jiti]]           | [[https://github.com/1hachem/lisptc][lisptc]]      |
| [[https://github.com/mattneel/elixos][elixos]]         |             |

* Screenshots

#+ATTR_HTML: :alt Autolith Lisp Machine startup screen
[[file:docs/screenshots/autolith-boot.png]]

#+ATTR_HTML: :alt Autolith session showing tool calls, an active plan, and the channel sidebar
[[file:docs/screenshots/autolith-session.png]]

#+ATTR_HTML: :alt Autolith welcome screen beside a list of channels
[[file:docs/screenshots/autolith-channels.png]]
