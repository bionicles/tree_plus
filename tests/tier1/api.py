from typing import TypeAlias
Entries: TypeAlias = list[str]
class Reader:
    size: int = 5
    @classmethod
    async def read(cls, key: str, /, *, n: int = 1) -> Entries:
        def clean(s):
            return s.strip()
        match key:
            case _: return [clean(key)] * n
    def _internal(self): ...
def last(): return 'def fake(): pass'
    # This indented comment is outside the final statement.
