"""Bounded, process-local state for previews and B-Fabric sample selections."""

from collections import OrderedDict
from dataclasses import dataclass
from secrets import token_urlsafe
from threading import Lock
from time import monotonic

from fastapi import HTTPException

Owner = tuple[str, ...]


@dataclass(frozen=True)
class Entry[T]:
    owner: Owner
    value: T
    deadline: float


class State[T]:
    def __init__(self, limit: int, lifetime: int) -> None:
        self._entries: OrderedDict[str, Entry[T]] = OrderedDict()
        self._limit = limit
        self._lifetime = lifetime
        self._lock = Lock()

    def add(self, owner: Owner, value: T) -> str:
        key = token_urlsafe(24)
        with self._lock:
            now = monotonic()
            while self._entries:
                oldest = next(iter(self._entries.values()))
                if oldest.deadline > now and len(self._entries) < self._limit:
                    break
                self._entries.popitem(last=False)
            self._entries[key] = Entry(owner, value, now + self._lifetime)
        return key

    def get(self, owner: Owner, key: str) -> T:
        with self._lock:
            entry = self._entries.get(key)
            if entry is not None and entry.owner == owner and entry.deadline > monotonic():
                return entry.value
        raise HTTPException(404, "This preview or sample selection has expired. Reload the source or build again.")
