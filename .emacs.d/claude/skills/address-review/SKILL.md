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

## You own this review

The second argument is the worktree the comments are about. Every `PATH` is
relative to it. Often it is not your own: Simon sends the review of a
subagent's worktree to you, the orchestrator that launched it.

You own the conversation, whoever changes the code. You triage every comment,
you write every reply and you set every state. Subagents you dispatch change
code and report back to you. They never read or write the comments file. That
keeps one writer on the file, and keeps you aware of where every comment
stands.

## Triage

Read every heading whose state is `OPEN`, the whole thread under each, and
the code each points at. Leave `ADDRESSED` and `RESOLVED` headings alone.
Then sort each open comment into one of three kinds:

- **A question.** Answer it yourself. If the answer shows the code is wrong,
  it is also a change request.
- **A change request.** It goes into the fix round below.
- **A request you think is wrong.** Do not make it. Reply with the concrete
  reason, so Simon can decide.

## A pull request under review

If the worktree's git dir has `agent-review/pr-url` (the comments file sits
beside it), the worktree is a checkout of someone else's pull request, at that
URL, that Simon is reviewing. His comments are either questions for you or
comments he will post to the author himself. Then you only answer:

- Reply to each `OPEN` comment that asks you something: what the code does,
  whether a concern holds, what the author probably meant, or better wording
  for a comment he will post. Read the code, and run read-only git and `gh pr
  view`/`gh pr diff` to answer. Then set it `ADDRESSED`, unless it asks for
  wording: leave that one `OPEN`, so Simon can edit it and post it.
- Leave alone a comment written to the author, not to you, and one whose last
  reply is already yours.
- There is no fix round. Change no code and no file but the comments file,
  commit nothing, and post nothing to GitHub or anywhere else. Simon posts
  from Emacs.

## The fix round

Make all the change requests for one worktree as one round, not one per
comment.

- **If your own instructions say you never edit code**, as an orchestrator's
  do, the round goes through your usual agents. For a ship-ticket PR that is a
  fix brief, brief-check, the implementer, then the verifier, like any other
  finding. Give the implementer each comment's ID, `PATH`, line and text, and
  the worktree. Tell it not to touch the comments file.
- **Otherwise make the changes yourself**, following the repository's own
  instructions (AGENTS.md, CLAUDE.md), including tests and build checks.

## Replies

Once a comment is answered, or its change is in and verified:

1. Append your reply as the last child heading of that comment: a line
   `** claude`, then the reply with every line indented by two spaces. Indent
   so no reply line can start with `*` and become a heading. Say what changed,
   where (file and line) and in which commit, or answer the question. Keep it
   short.
2. Change that comment's state from `OPEN` to `ADDRESSED`.

Edit the file with the Edit tool, one comment at a time, so Simon sees replies
appear as you go. Answer the questions and pushbacks right away, before the
fix round finishes. Never edit Simon's text, never delete a comment, and never
set `RESOLVED`. Only Simon resolves comments.

When every `OPEN` comment is `ADDRESSED`, give a short summary in the chat: one
line per comment, with its ID, and whether its change is verified.
