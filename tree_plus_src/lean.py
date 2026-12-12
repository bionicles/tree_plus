"""Source outlines for Lean 4, without starting Lean or loading imports."""

import re
from typing import List

# Skip literals atomically in both passes. A prime in a name isn't a quote.
_LITERAL = r""""(?:[^"\\]|\\[\s\S])*"|'(?:[^'\\\n]|\\.)'|«[^»]*»"""
_SPECIAL = re.compile(_LITERAL + r"|--[^\n]*|/-")
_BLOCK = re.compile(r"/-|-/")
_HEADING = re.compile(r"^#{1,6}\s+\S")
_COMMAND = re.compile(
    r"(?:@\[[^\]]*\]\s*)*"
    r"(?:(?:public|private|protected|noncomputable|partial|unsafe|"
    r"local|scoped|meta|nonrec)\s+)*"
    r"(def|theorem|lemma|axiom|abbrev|opaque|instance|example|structure|class|"
    r"inductive|coinductive|constant|variable|universe|import|namespace|section|"
    r"mutual|end)(?=\s|:|$)"
)
_ATTRIBUTE = re.compile(r"(?:@\[[^\]]*\]\s*)+")
_BOUNDARY = re.compile(
    _LITERAL + r"|[()\[\]{}⦃⦄⟨⟩]|:=|\b(?:match|where|let|have|deriving)\b"
)


def _code(source: str) -> str:
    """Strip nested comments, keeping /-! headings in source order."""
    parts = []
    pos = 0
    while match := _SPECIAL.search(source, pos):
        parts.append(source[pos : match.start()])
        pos = match.end()
        token = match.group()
        if token == "/-":
            start = pos
            depth = 1
            for delimiter in _BLOCK.finditer(source, pos):
                depth += 1 if delimiter.group() == "/-" else -1
                if not depth:
                    pos = delimiter.end()
                    break
            else:
                break
            if source.startswith("!", start):
                for line in source[start + 1 : pos - 2].splitlines():
                    if _HEADING.match(line.strip()):
                        parts.append("\n/-! " + line.strip() + "\n")
            parts.append(" ")
        elif not token.startswith("--"):
            parts.append(token.replace("\n", " "))
    else:
        parts.append(source[pos:])
    return "".join(parts)


def outline(source: str) -> List[str]:
    """Keep signatures and propositions. A body starts outside the binders."""
    result = []
    header = []
    attributes = []
    indent = depth = bindings = 0
    inductive = False
    match_indent = None
    for raw in _code(source.lstrip("\ufeff")).splitlines():
        line = raw.strip()
        if not line:
            continue
        column = len(raw) - len(raw.lstrip())
        command = _COMMAND.match(line)
        if header and (
            command
            or column <= indent
            or (
                line.startswith("|")
                and (
                    inductive
                    or (
                        not depth
                        and (match_indent is None or column < match_indent)
                        and "=>" in line
                    )
                )
            )
        ):
            result.append("\n".join(header))
            header = []
        if not header:
            if _ATTRIBUTE.fullmatch(line):
                attributes.append(line)
                continue
            if attributes:
                if command:
                    line = " ".join(attributes + [line])
                attributes.clear()
            if line.startswith("/-! "):
                result.append(line[4:])
            if not command:
                continue
            if command[1] in ("import", "namespace", "section", "mutual", "end"):
                result.append(line)
                continue
            indent, depth, bindings = column, 0, 0
            match_indent = None
            inductive = command[1] in ("inductive", "coinductive")

        # Layout matters in propositions containing let bindings.
        if header:
            line = raw.rstrip()
        for match in _BOUNDARY.finditer(line):
            token = match.group()
            if token in "([{⦃⟨":
                depth += 1
            elif token in ")]}⦄⟩":
                depth = max(0, depth - 1)
            elif depth == 0:
                if (
                    token == "match"
                    and match_indent is None
                    and not re.search(r"\bwith\s*\|", line[match.end() :])
                ):
                    match_indent = column
                elif token in ("let", "have"):
                    bindings += 1
                elif token == ":=" and bindings:
                    bindings -= 1
                elif token in (":=", "where", "deriving"):
                    prefix = line[: match.start()].rstrip()
                    if prefix:
                        header.append(prefix)
                    result.append("\n".join(header))
                    header = []
                    break
        else:
            header.append(line)
    if header:
        result.append("\n".join(header))
    return result


_NAME = re.compile(r"(?:«[^»]+»|[^\s:({\[⦃«])+")


def compact(label: str) -> str:
    """Keep named declarations searchable and anonymous statements distinct."""
    command = _COMMAND.match(label)
    if not command or command[1] in ("example", "variable", "universe", "import"):
        return label
    rest = label[command.end() :]
    if command[1] == "class" and rest.startswith(" inductive "):
        rest = rest[len(" inductive") :]
    name = _NAME.match(rest.lstrip())
    if not name:
        return label
    return label[: len(label) - len(rest.lstrip()) + name.end()]
