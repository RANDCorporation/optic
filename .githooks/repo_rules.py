#!/usr/bin/env python3
"""Repository rule checks shared by the git hooks and Claude Code hooks.

Per-repository settings live in .githooks/config.json next to this file.

Subcommands:
  pre-commit            check paths of staged additions, run extra pre-commit checks
  commit-msg FILE       require an issue/PR reference, or a small chore: commit
  pre-push REMOTE       check commits, binaries, branch names, main-push size, references
  claude-pretool        Claude Code PreToolUse hook (reads the hook JSON on stdin)
  audit                 check every tracked path

Standard library only (Python 3.9+), so it runs without a project environment.
"""

from __future__ import annotations

import json
import os
import re
import shlex
import shutil
import subprocess
import sys
from pathlib import PurePosixPath

HERE = os.path.dirname(os.path.abspath(__file__))
DEFAULTS = {
    "tracker": "github",
    "main": "main",
    "enforce_remotes": ["origin"],
    "max_main_lines": 400,
    "chore_max_lines": 400,
    "min_issue_description": 40,
    "branch_rule": True,
    "root_allowed": None,
    "lowercase_names": False,
    "caps_allowed": ["README", "CLAUDE", "LICENSE"],
    "notebooks_dir": None,
    "uv_only": False,
    "binary_allowed": None,
    "binary_needs_tag": [],
    "blocked_paths": [],
    "extra_pre_commit": [],
    "extra_pre_push": [],
}


def load_config() -> dict:
    cfg = dict(DEFAULTS)
    path = os.path.join(HERE, "config.json")
    if os.path.exists(path):
        with open(path) as f:
            cfg.update(json.load(f))
    return cfg


CFG = load_config()
HOOKS_PATH = os.path.basename(HERE)
GITHUB = CFG["tracker"] == "github"
MAIN = CFG["main"]
CHORE_PREFIX = "chore:"
ZERO = "0" * 40
NOTEBOOK_EXT = {".qmd", ".ipynb", ".rmd"}
NON_UV_DEPS = {"requirements.txt", "setup.py", "setup.cfg", "pipfile", "pipfile.lock", "environment.yml", "environment.yaml"}
BINARY_EXT = {
    ".html", ".htm", ".pdf", ".docx", ".doc", ".pptx", ".ppt", ".xlsx", ".xls",
    ".png", ".jpg", ".jpeg", ".gif", ".tif", ".tiff", ".bmp", ".webp",
    ".zip", ".gz", ".tgz", ".bz2", ".xz", ".7z", ".tar",
    ".rds", ".rda", ".rdata", ".parquet", ".feather", ".arrow", ".pkl", ".pickle",
    ".h5", ".hdf5", ".npy", ".npz", ".sqlite", ".db", ".jld2", ".mat", ".pt", ".safetensors",
}
NOTEBOOK_ENTRY = re.compile(r"^\d{2}_[a-z0-9][a-z0-9_-]*(\.[A-Za-z0-9.]+)?$")
BRANCH_NAME = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]*/[a-z0-9][a-z0-9._-]*$")
if GITHUB:
    REFERENCE = re.compile(r"(?<![\w&/])#\d+\b|/(issues|pull)/\d+")
    ISSUE_REF = re.compile(r"(?<![\w&/])#(\d+)\b|/(?:issues|pull)/(\d+)")
    MR_REF = re.compile(r"(?!x)x")
    REF_HINT = "an issue or pull request (#N)"
else:
    REFERENCE = re.compile(r"(?<![\w&/])[#!]\d+\b|/-/(issues|merge_requests)/\d+")
    ISSUE_REF = re.compile(r"(?<![\w&/])#(\d+)\b|/-/issues/(\d+)")
    MR_REF = re.compile(r"(?<![\w&/])!(\d+)\b|/-/merge_requests/(\d+)")
    REF_HINT = "an issue (#N) or merge request (!N)"
CLI = "gh" if GITHUB else "glab"


def git(*args: str, check: bool = True) -> str:
    r = subprocess.run(["git", *args], capture_output=True, text=True)
    if check and r.returncode != 0:
        raise RuntimeError(f"git {' '.join(args)} failed: {r.stderr.strip()}")
    return r.stdout


def under(path: str, prefixes: list[str]) -> bool:
    return any(path == p.rstrip("/") or path.startswith(p.rstrip("/") + "/") for p in prefixes)


def is_binary_name(path: str) -> bool:
    return PurePosixPath(path).suffix.lower() in BINARY_EXT


def path_errors(path: str) -> list[str]:
    """Rules for a path being added to the repository (relative to the repo root)."""
    parts = PurePosixPath(path).parts
    errors = []
    if not parts:
        return errors
    root_allowed = CFG["root_allowed"]
    if root_allowed is not None and parts[0] not in root_allowed:
        kind = "file" if len(parts) == 1 else "folder"
        errors.append(f"{path}: new root {kind} '{parts[0]}' is not allowed (root is fixed; see CLAUDE.md)")
    if CFG["lowercase_names"]:
        for part in parts:
            stem = part.lstrip(".").split(".")[0]
            letters = [c for c in stem if c.isalpha()]
            if letters and not any(c.islower() for c in letters) and stem not in CFG["caps_allowed"]:
                errors.append(f"{path}: all-caps name '{part}' is not allowed; use lowercase")
    if CFG["uv_only"] and PurePosixPath(path).name.lower() in NON_UV_DEPS:
        errors.append(f"{path}: Python dependencies are managed with uv (pyproject.toml + uv.lock)")
    for pattern in CFG["blocked_paths"]:
        if re.search(pattern, path):
            errors.append(f"{path}: matches blocked path pattern '{pattern}' (scratch files stay untracked)")
    nb = CFG["notebooks_dir"]
    if nb:
        ext = PurePosixPath(path).suffix.lower()
        if parts[0] == nb:
            if len(parts) > 1 and not NOTEBOOK_ENTRY.match(parts[1]):
                errors.append(
                    f"{path}: everything in {nb}/ must start with a two-digit number, "
                    f"e.g. {nb}/02_topic.qmd or {nb}/02_topic/ for its helpers"
                )
        elif ext in NOTEBOOK_EXT:
            errors.append(f"{path}: notebooks live only in {nb}/, as NN_name{ext}")
    allowed = CFG["binary_allowed"]
    if allowed is not None and is_binary_name(path) and not under(path, allowed):
        errors.append(f"{path}: binary or rendered files are only allowed in {', '.join(allowed) or 'no folder'}")
    return errors


def numstat_lines(numstat: str) -> int:
    total = 0
    for line in numstat.splitlines():
        a, d, _ = line.split("\t", 2)
        total += (int(a) if a != "-" else 0) + (int(d) if d != "-" else 0)
    return total


def message_errors(sha: str, message: str, size: int) -> list[str]:
    body = "\n".join(line for line in message.splitlines() if not line.startswith("#"))
    subject = body.strip().splitlines()[0] if body.strip() else ""
    if subject.startswith(("Merge ", "Revert ", "fixup! ", "squash! ")):
        return []
    if REFERENCE.search(body):
        return []
    limit = CFG["chore_max_lines"]
    if subject.startswith(CHORE_PREFIX):
        if limit is None or size <= limit:
            return []
        return [f"{sha[:10]} '{subject}': {size} changed lines is too large for an unreferenced chore commit"]
    return [
        f"{sha[:10]} '{subject}': commit message must reference {REF_HINT}, "
        f"or start with '{CHORE_PREFIX}' for a small non-substantive change"
    ]


def commit_files(sha: str) -> list[tuple[str, str, bool]]:
    """(status, path, git_detects_binary) for every file a commit touches."""
    numstat = git("diff-tree", "--no-commit-id", "--root", "-r", "-M", "--numstat", sha)
    binary = {line.split("\t")[-1] for line in numstat.splitlines() if line.startswith("-\t-\t")}
    out = []
    for line in git("diff-tree", "--no-commit-id", "--root", "-r", "-M", "--name-status", sha).splitlines():
        fields = line.split("\t")
        status, path = fields[0][0], fields[-1]
        if status == "D":
            continue
        out.append((status, path, path in binary))
    return out


def lfs_paths() -> set[str]:
    return set(git("lfs", "ls-files", "--name-only", check=False).splitlines()) if shutil.which("git-lfs") else set()


def commit_errors(sha: str, tagged: set[str], lfs: set[str]) -> list[str]:
    size = numstat_lines(git("diff-tree", "--no-commit-id", "--root", "-r", "--numstat", sha))
    errors = message_errors(sha, git("log", "-1", "--format=%B", sha), size)
    allowed = CFG["binary_allowed"]
    for status, path, binary in commit_files(sha):
        if status in "ACR":
            errors += path_errors(path)
        if (binary or is_binary_name(path)) and under(path, CFG["binary_needs_tag"]) and sha not in tagged:
            errors.append(
                f"{sha[:10]} {path}: binary or rendered output here requires a git tag on this commit "
                f"(git tag -a <name> {sha[:10]} -m '...' and push the tag with the branch)"
            )
        elif binary and allowed is not None and not under(path, allowed) and path not in lfs:
            errors.append(f"{sha[:10]} {path}: binary files are only allowed in {', '.join(allowed) or 'no folder'}")
    return errors


def project_path(remote: str) -> str | None:
    url = git("remote", "get-url", remote, check=False).strip() or remote
    m = re.search(r"[:/]([^:]+?/[^/]+?)(\.git)?/?$", url.split("://")[-1].split("@")[-1])
    return m.group(1) if m else None


def api(path: str) -> dict | None:
    if not shutil.which(CLI):
        return None
    r = subprocess.run([CLI, "api", path], capture_output=True, text=True)
    if r.returncode != 0:
        return None
    return json.loads(r.stdout)


def reference_errors(messages: list[str], project: str) -> list[str]:
    text = "\n".join(messages)
    issues = {int(a or b) for a, b in ISSUE_REF.findall(text)}
    mrs = {int(a or b) for a, b in MR_REF.findall(text)}
    if not issues and not mrs:
        return []
    if not shutil.which(CLI):
        return [f"{CLI} is not installed, so referenced issues cannot be verified (brew install {CLI}; {CLI} auth login)"]
    errors = []
    minimum = CFG["min_issue_description"]
    if GITHUB:
        for n in sorted(issues):
            item = api(f"repos/{project}/issues/{n}")
            kind = "pull request" if item and "pull_request" in item else "issue"
            if item is None:
                errors.append(f"#{n} is not an issue or pull request in {project}; create it first (gh issue create)")
            elif len((item.get("body") or "").strip()) < minimum:
                errors.append(f"{kind} #{n} has no description; it must explain why the work is being done")
        return errors
    enc = project.replace("/", "%2F")
    for n in sorted(issues):
        issue = api(f"projects/{enc}/issues/{n}")
        if issue is None:
            errors.append(f"issue #{n} does not exist in {project}; create it first (glab issue create)")
        elif len((issue.get("description") or "").strip()) < minimum:
            errors.append(f"issue #{n} has no description; it must explain why the work is being done")
    for n in sorted(mrs):
        if api(f"projects/{enc}/merge_requests/{n}") is None:
            errors.append(f"merge request !{n} does not exist in {project}")
    return errors


def username() -> str | None:
    user = api("user")
    if not user:
        return None
    return user.get("login") if GITHUB else user.get("username")


def branch_errors(branch: str, user: str | None) -> list[str]:
    if branch == MAIN or not CFG["branch_rule"]:
        return []
    who = user or "<user>"
    if not BRANCH_NAME.match(branch):
        return [f"branch '{branch}' must be named {who}/short-name (lowercase, hyphens), e.g. {who}/fix-se-bug"]
    prefix = branch.split("/", 1)[0]
    if user and prefix != user:
        return [f"branch '{branch}' must start with your {CLI} username: {user}/{branch.split('/', 1)[1]}"]
    return []


def report(errors: list[str], context: str) -> int:
    if not errors:
        return 0
    print(f"\n{context} blocked by repository rules ({HOOKS_PATH}/config.json):", file=sys.stderr)
    for e in dict.fromkeys(errors):
        print(f"  - {e}", file=sys.stderr)
    return 1


def run_extra(commands: list[str], root: str) -> int:
    for c in commands:
        r = subprocess.run(c, shell=True, cwd=root)
        if r.returncode != 0:
            print(f"\nrepo_rules: extra check failed: {c}", file=sys.stderr)
            return 1
    return 0


def root_dir() -> str:
    return git("rev-parse", "--show-toplevel", check=False).strip() or os.getcwd()


def cmd_pre_commit() -> int:
    errors, warnings = [], []
    out = git("diff", "--cached", "--name-status", "-M", "--diff-filter=ACR")
    for line in out.splitlines():
        path = line.split("\t")[-1]
        errors += path_errors(path)
        if is_binary_name(path) and under(path, CFG["binary_needs_tag"]):
            warnings.append(f"{path}: this commit must be tagged before it is pushed")
    for w in warnings:
        print(f"repo_rules: {w}", file=sys.stderr)
    return report(errors, "Commit") or run_extra(CFG["extra_pre_commit"], root_dir())


def cmd_commit_msg(path: str) -> int:
    with open(path) as f:
        message = f.read()
    size = numstat_lines(git("diff", "--cached", "--numstat"))
    return report(message_errors("new", message, size), "Commit")


def cmd_pre_push(remote: str) -> int:
    updates = [line.split() for line in sys.stdin.read().splitlines() if line.strip()]
    if remote not in CFG["enforce_remotes"]:
        return 0
    pushed_tags = {lsha for lref, lsha, _, _ in updates if lref.startswith("refs/tags/")}
    remote_tags = {line.split()[0] for line in git("ls-remote", "--tags", remote, check=False).splitlines()}
    tagged = set()
    for sha in pushed_tags | remote_tags:
        target = git("rev-parse", f"{sha}^{{commit}}", check=False).strip()
        if target:
            tagged.add(target)

    errors, messages = [], []
    user = username() if CFG["branch_rule"] else None
    lfs = lfs_paths()
    for local_ref, local_sha, remote_ref, remote_sha in updates:
        if local_sha == ZERO or not remote_ref.startswith("refs/heads/"):
            continue
        if remote_sha == ZERO:
            errors += branch_errors(remote_ref[len("refs/heads/"):], user)
        commits = git("rev-list", "--no-merges", local_sha, "--not", f"--remotes={remote}").split()
        for sha in commits:
            errors += commit_errors(sha, tagged, lfs)
            messages.append(git("log", "-1", "--format=%B", sha))
        limit = CFG["max_main_lines"]
        if limit is not None and remote_ref == f"refs/heads/{MAIN}" and remote_sha != ZERO:
            n = numstat_lines(git("diff", "--numstat", remote_sha, local_sha))
            if n > limit:
                errors.append(
                    f"pushing {n} changed lines straight to {MAIN} (limit {limit}); "
                    f"push a branch and open a {'pull' if GITHUB else 'merge'} request instead"
                )
    project = project_path(remote)
    if project:
        errors += reference_errors(messages, project)
    return report(errors, "Push") or run_extra(CFG["extra_pre_push"], root_dir())


def cmd_audit() -> int:
    return report([e for p in git("ls-files").splitlines() for e in path_errors(p)], "Audit")


BASH_BLOCKS = [
    (re.compile(r"\bgit\b.*\s--no-verify\b"), "do not bypass the repository git hooks (--no-verify)"),
    (re.compile(r"\bgit\s+commit\b[^;&|]*\s-[a-zA-Z]*n[a-zA-Z]*\b"), "do not bypass the commit hooks (git commit -n)"),
    (
        re.compile(
            r"\bgit\b[^;&|]*\bconfig\b[^;&|]*(--unset[^;&|]*\bcore\.hooksPath\b|\bcore\.hooksPath[ \t]+(?![\"']?"
            + re.escape(HOOKS_PATH)
            + r"\b)[^\s;&|])"
        ),
        f"core.hooksPath must stay {HOOKS_PATH}",
    ),
    (re.compile(r"\bgit\b[^;&|]*\s-c\s+core\.hooksPath\b"), f"core.hooksPath must stay {HOOKS_PATH}"),
    (
        re.compile(rf"\bgit\s+push\b.*(--force\b|\s-f\b).*\b{MAIN}\b|\bgit\s+push\b.*\b{MAIN}\b.*(--force\b|\s-f\b)"),
        f"do not force-push {MAIN}",
    ),
]
UV_BLOCK = (re.compile(r"(^|[\s;&|(])(pip3?|python3?\s+-m\s+pip|conda)\s+install\b"), "manage Python dependencies with uv (uv add / uv sync)")


def ensure_hooks_path(root: str) -> str | None:
    """Point core.hooksPath at the repository hooks; return an error if that fails."""
    if not os.path.isdir(os.path.join(root, HOOKS_PATH)):
        return None
    current = subprocess.run(["git", "-C", root, "config", "core.hooksPath"], capture_output=True, text=True).stdout.strip()
    if current == HOOKS_PATH:
        return None
    r = subprocess.run(["git", "-C", root, "config", "core.hooksPath", HOOKS_PATH], capture_output=True, text=True)
    if r.returncode != 0:
        return f"the repository git hooks are not active and could not be enabled: {r.stderr.strip()}"
    print(f"repo_rules: enabled git hooks (core.hooksPath = {HOOKS_PATH})", file=sys.stderr)
    return None


def created_branches(command: str) -> list[str]:
    """Branch names a shell command creates or renames to with git checkout -b, switch -c or branch."""
    names = []
    for segment in re.split(r"&&|\|\||[;|\n]", command):
        try:
            words = shlex.split(segment)
        except ValueError:
            continue
        while words and words[0] != "git":
            words = words[1:]
        if len(words) < 3:
            continue
        sub, rest = words[1], words[2:]
        if sub in {"checkout", "switch"}:
            for flag in ("-b", "-B", "-c", "-C"):
                if flag in rest and rest.index(flag) + 1 < len(rest):
                    names.append(rest[rest.index(flag) + 1])
        elif sub == "worktree" and rest and rest[0] == "add":
            for flag in ("-b", "-B"):
                if flag in rest and rest.index(flag) + 1 < len(rest):
                    names.append(rest[rest.index(flag) + 1])
        elif sub == "branch":
            args = [w for w in rest if not w.startswith("-")]
            if any(w in rest for w in ("-m", "-M")):
                names += args[-1:]
            elif not any(w.startswith("-") for w in rest):
                names += args[:1]
    return names


def cmd_claude_pretool() -> int:
    event = json.load(sys.stdin)
    tool = event.get("tool_name", "")
    inp = event.get("tool_input", {})
    root = root_dir()
    hooks_error = ensure_hooks_path(root)
    reasons = [hooks_error] if hooks_error else []
    if tool == "Bash":
        cmd = inp.get("command", "")
        blocks = BASH_BLOCKS + ([UV_BLOCK] if CFG["uv_only"] else [])
        reasons += [why for pattern, why in blocks if pattern.search(cmd)]
        branches = created_branches(cmd)
        if branches and CFG["branch_rule"]:
            user = username()
            reasons += [e for b in branches for e in branch_errors(b, user)]
    elif tool in {"Write", "NotebookEdit"}:
        target = os.path.abspath(inp.get("file_path") or inp.get("notebook_path") or "")
        if target.startswith(root + os.sep) and not os.path.exists(target):
            rel = os.path.relpath(target, root).replace(os.sep, "/")
            reasons += path_errors(rel)
    if not reasons:
        return 0
    print("Blocked by repository rules:\n- " + "\n- ".join(reasons), file=sys.stderr)
    return 2


def main(argv: list[str]) -> int:
    if not argv:
        print(__doc__, file=sys.stderr)
        return 2
    cmd, args = argv[0], argv[1:]
    handlers = {
        "pre-commit": cmd_pre_commit,
        "commit-msg": lambda: cmd_commit_msg(args[0]),
        "pre-push": lambda: cmd_pre_push(args[0]),
        "audit": cmd_audit,
        "claude-pretool": cmd_claude_pretool,
    }
    if cmd not in handlers:
        print(f"unknown subcommand {cmd}\n{__doc__}", file=sys.stderr)
        return 2
    return handlers[cmd]()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
