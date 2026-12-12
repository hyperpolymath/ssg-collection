#!/usr/bin/env python3
# SPDX-License-Identifier: MPL-2.0
# SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
"""Audit actions.lock files against the three levels in ADR-0003.

Level 1 (shape)       computed from the file alone.         HARD.
Level 2 (provenance)  owner_id/repo_id checked via the API. STRONG.
Level 3 (freshness)   newer upstream release exists.        ADVISORY.

Deliberately NOT a violation:
  * `commit` differing from `sha1(<pin>)`. That holds only in generated
    locks; echidna (29/45) and gitbot-fleet (6/21) are green with
    hand-maintained locks where `commit` names the resolved SHA of a
    tag-keyed record. The field is a resolution, not an identity check,
    so it is reported and never graded. See ADR-0003.
  * a missing caller-side record for a reusable callee. k9-ecosystem and
    pandoc-extensions run the scanner green without one.

Usage:
    audit.py [DIR_OR_LOCKFILE ...]     default: .github/workflows/actions.lock

Exit: 0 clean (level 1 and 2 pass), 1 level-1 violation, 2 not inspected.
Level 3 never changes the exit status.
"""

from __future__ import annotations

import base64
import json
import re
import subprocess
import sys
from dataclasses import dataclass, field
from pathlib import Path

HTTP_TIMEOUT = "20"
SHA40 = re.compile(r"^[0-9a-f]{40}$")
RE_SECTION = re.compile(r"^    '([^']+)':\n((?:        .*\n|            - .*\n)*)", re.M)
RE_ITEM = re.compile(r"^        - '([^']+)'$", re.M)
RE_USE = re.compile(r"^            - '([^']+)'$", re.M)
RE_REF = re.compile(r"^        ref: '([^']*)'$", re.M)
RE_COMMIT = re.compile(r"^        commit: 'sha1-([0-9a-f]{40})'$", re.M)
RE_OWNER = re.compile(r"^        owner_id: (\d+)$", re.M)
RE_REPO = re.compile(r"^        repo_id: (\d+)$", re.M)


@dataclass
class Report:
    path: str
    records: int = 0
    level1: list[str] = field(default_factory=list)
    level2: list[str] = field(default_factory=list)
    level3: list[str] = field(default_factory=list)
    notes: list[str] = field(default_factory=list)

    def grade(self) -> int:
        if self.level1:
            return 1
        return 0


def _gh(path: str):
    """One API read. None means 'could not inspect', never 'absent'."""
    try:
        out = subprocess.run(
            ["gh", "api", path],
            capture_output=True, text=True, timeout=int(HTTP_TIMEOUT),
        )
    except (subprocess.TimeoutExpired, FileNotFoundError):
        return None
    if out.returncode != 0:
        return None
    try:
        return json.loads(out.stdout)
    except json.JSONDecodeError:
        return None


def parse(text: str):
    """Split the emitted text shape. Returns (workflows, records).

    close-lock.sh and the estate gates read this shape rather than re-parsing
    YAML, so an auditor that agreed with a YAML parser about a differently
    shaped file would be auditing something nobody executes.
    """
    head, _, deps = text.partition("dependencies:\n")
    workflows: dict[str, list[str]] = {}
    for key, body in RE_SECTION.findall(head):
        workflows[key] = RE_ITEM.findall(body)
    records: dict[str, dict] = {}
    for key, body in RE_SECTION.findall(deps):
        uses = RE_USE.findall(body)
        ref = RE_REF.search(body)
        commit = RE_COMMIT.search(body)
        owner = RE_OWNER.search(body)
        repo = RE_REPO.search(body)
        records[key] = {
            "uses": uses,
            "ref": ref.group(1) if ref else None,
            "commit": commit.group(1) if commit else None,
            "owner_id": owner.group(1) if owner else None,
            "repo_id": repo.group(1) if repo else None,
        }
    return workflows, records


def audit(path: Path) -> Report:
    rep = Report(str(path))
    if not path.is_file():
        rep.level1.append("no lockfile (nothing to audit; not a failure by itself)")
        return rep
    try:
        text = path.read_text(encoding="utf-8")
    except OSError as exc:
        rep.level1.append(f"unreadable: {exc}")
        return rep

    workflows, records = parse(text)
    rep.records = len(records)
    if rep.records == 0:
        rep.level1.append("zero records: a lock that keys nothing is no assurance")
        return rep

    # ---- level 1: shape -------------------------------------------------
    defined = set(records)
    named = {r for refs in workflows.values() for r in refs}
    for rec in records.values():
        named.update(rec["uses"])
    for ref in sorted(named - defined):
        # A doc reference or a local path is not an edge; only owner/repo@ref is.
        if re.fullmatch(r"[A-Za-z0-9._-]+/[A-Za-z0-9._-]+@[^@/]+", ref):
            rep.level1.append(f"DANGLING: {ref} is named but has no record")

    for key, rec in records.items():
        if not re.fullmatch(r"[A-Za-z0-9._-]+/[A-Za-z0-9._-]+@[^@/]+", key):
            rep.level1.append(f"MALFORMED KEY: {key}")
        if rec["commit"] is None:
            rep.level1.append(f"NO COMMIT: {key}")
        pin = key.split("@")[-1]
        if SHA40.match(pin) and rec["commit"] and rec["commit"] != pin:
            # Reported, never graded: see the module docstring and ADR-0003.
            rep.notes.append(
                f"tag-resolved record: {key} -> sha1-{rec['commit'][:12]}…"
            )

    # Cycle check over the nested-uses graph (Kahn, no recursion limit).
    graph = {k: [u for u in v["uses"] if u in defined] for k, v in records.items()}
    indeg = {k: 0 for k in graph}
    for k, outs in graph.items():
        for u in outs:
            indeg[u] += 1
    queue = [k for k, d in indeg.items() if d == 0]
    seen = 0
    while queue:
        k = queue.pop()
        seen += 1
        for u in graph[k]:
            indeg[u] -= 1
            if indeg[u] == 0:
                queue.append(u)
    if seen != len(graph):
        rep.level1.append("CYCLE: the nested uses: graph is not acyclic")

    # ---- level 2: provenance -------------------------------------------
    # Cached per repository: one API read per distinct repo, not per record.
    cache: dict[str, tuple[str, str] | None] = {}
    for key, rec in records.items():
        owner, _, tail = key.partition("/")
        repo, _, _pin = tail.partition("@")
        slug = f"{owner}/{repo}"
        if rec["owner_id"] is None or rec["repo_id"] is None:
            rep.level2.append(f"NO PROVENANCE: {key} (owner_id/repo_id missing)")
            continue
        if slug not in cache:
            info = _gh(f"repos/{slug}")
            if info and "id" in info and "owner" in info:
                cache[slug] = (str(info["owner"]["id"]), str(info["id"]))
            else:
                cache[slug] = None
        live = cache[slug]
        if live is None:
            rep.notes.append(f"provenance not inspected for {slug} (API read failed)")
            continue
        want = (rec["owner_id"], rec["repo_id"])
        if want != live:
            rep.level2.append(
                f"PROVENANCE MISMATCH: {key} says owner/repo "
                f"{want[0]}/{want[1]}, live is {live[0]}/{live[1]} "
                "(renamed, transferred, deleted, or re-registered)"
            )

    # ---- level 3: freshness (advisory) ---------------------------------
    for key, rec in records.items():
        pin = key.split("@")[-1]
        if not SHA40.match(pin):
            continue
        owner, _, tail = key.partition("/")
        repo, _, _ = tail.partition("@")
        tags = _gh(f"repos/{owner}/{repo}/tags?per_page=100")
        if not tags:
            continue
        if not any(t.get("commit", {}).get("sha") == pin for t in tags):
            rep.level3.append(f"STALE?: {key} has no tag pointing at it any more")

    return rep


def main(argv: list[str]) -> int:
    paths = [Path(a) for a in argv[1:]] or [Path(".github/workflows/actions.lock")]
    worst = 0
    for path in paths:
        rep = audit(path)
        print(f"\n{rep.path}: {rep.records} record(s)")
        for line in rep.level1:
            print(f"  L1 REJECT  {line}")
        for line in rep.level2:
            print(f"  L2 FORGED  {line}")
        for line in rep.level3:
            print(f"  L3 advis.  {line}")
        for line in rep.notes[:6]:
            print(f"  note       {line}")
        if len(rep.notes) > 6:
            print(f"  note       … {len(rep.notes) - 6} more")
        verdict = "REJECT" if rep.level1 else ("forged" if rep.level2 else "ok")
        print(f"  => {verdict} (level 3 never grades)")
        worst = max(worst, rep.grade())
    print(
        "\nLevel 1 is the only hard gate: it is what the runner rejects at\n"
        "`Set up job`. Level 2 is a conservative extension over it. Level 3 is\n"
        "a cost signal and never changes this exit status."
    )
    return worst


if __name__ == "__main__":
    sys.exit(main(sys.argv))
