---
name: address-review
description: Address Simon's local review comments on this worktree's diff, written in Emacs with su-review. Use when invoked as /address-review <comments file> <worktree>, or when asked to address, answer or work through review comments in an agent-review org file.
---

# Address review comments

Simon reviewed the diff of a worktree in Emacs and left comments, the way
he would on a GitHub PR. The arguments are the comments file, then the
worktree: $ARGUMENTS

## The file

An Org file with one top-level heading per comment:

```org
#+TODO: OPEN ADDRESSED | RESOLVED
* OPEN src/Foo.scala:42
:PROPERTIES:
:ID: 3
:PATH: src/Foo.scala
:SIDE: new
:LINE: 42
:SHA: 1a2b3c...
:LINE_TEXT: val x = foo.getOrElse(0)
:END:
  The comment, indented.
** simunge
  A later reply from Simon (headed with his login), indented.
```

- `PATH` is relative to the repository root. `SIDE` is `new` for a line in the
  current code, or `old` for a removed line, numbered in the base version.
- `LINE` and `LINE_TEXT` are where the comment was written, at commit `SHA`.
  Earlier fixes may have moved the line, so find it by `LINE_TEXT` near `LINE`,
  not by the number alone.
- The thread under the drawer is the conversation so far, oldest first.

## Which worktree

The second argument is the worktree the comments are about. Every `PATH` is
relative to it.

- If it is your own working directory, do the work yourself.
- If it is another worktree, the work was probably done by a subagent you
  launched. Then hand the review to that subagent if you can still reach it,
  or launch a new agent in that worktree with this skill and both arguments.
  Do it yourself only when your own instructions say you edit code. An
  orchestrator that only dispatches should keep doing that.

## What to do

Work through every heading whose state is `OPEN`, in order. Leave `ADDRESSED`
and `RESOLVED` headings alone.

1. Read the comment and the whole thread, then the code it points at.
2. Decide which kind it is:
   - **A change request.** Make the change. Follow the repository's own
     instructions (AGENTS.md, CLAUDE.md) as for any other change, including
     tests and build checks.
   - **A question.** Answer it. Change code only if the answer shows it is
     wrong.
   - **A request you think is wrong.** Do not make it. Say why, with the
     concrete reason, so Simon can decide.
3. Append your reply as the last child heading of that comment: a line
   `** claude`, then the reply with every line indented by two spaces. Indent
   so no reply line can start with `*` and become a heading. Say what you
   changed and where (file and line), or answer the question. Keep it short.
4. Change that comment's state from `OPEN` to `ADDRESSED`.

Edit the file with the Edit tool, one comment at a time, so Simon sees replies
appear as you go. Never edit Simon's text, never delete a comment, and never
set `RESOLVED`. Only Simon resolves comments.

When every `OPEN` comment is `ADDRESSED`, give a short summary in the chat: one
line per comment, with its ID.
