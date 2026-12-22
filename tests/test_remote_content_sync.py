import logging
import uuid
from types import SimpleNamespace

import pytest

from khoj.database.models import Entry as DbEntry
from khoj.processor.content.github.github_to_entries import GithubToEntries
from khoj.processor.content.notion.notion_to_entries import NotionToEntries
from khoj.processor.content.plaintext.plaintext_to_entries import PlaintextToEntries
from khoj.utils.rawconfig import Entry

logger = logging.getLogger(__name__)


def make_entry(filename: str, content: str) -> Entry:
    return Entry(
        raw=content,
        compiled=f"{filename}\n{content}",
        heading=filename,
        file=filename,
        corpus_id=uuid.uuid4(),
    )


@pytest.mark.django_db
def test_update_embeddings_deletes_stale_entries_for_full_snapshot(search_config, default_user):
    processor = PlaintextToEntries()
    processor.update_embeddings(
        default_user,
        [make_entry("old.txt", "old content")],
        DbEntry.EntryType.GITHUB,
        DbEntry.EntrySource.GITHUB,
        key="compiled",
        logger=logger,
        delete_stale_entries=True,
    )
    assert list(DbEntry.objects.filter(user=default_user).values_list("file_path", flat=True)) == ["old.txt"]

    processor.update_embeddings(
        default_user,
        [make_entry("new.txt", "new content")],
        DbEntry.EntryType.GITHUB,
        DbEntry.EntrySource.GITHUB,
        key="compiled",
        logger=logger,
        delete_stale_entries=True,
    )
    assert list(DbEntry.objects.filter(user=default_user).values_list("file_path", flat=True)) == ["new.txt"]


@pytest.mark.parametrize(
    "processor,file_type,source",
    [
        (GithubToEntries, DbEntry.EntryType.GITHUB, DbEntry.EntrySource.GITHUB),
        (NotionToEntries, DbEntry.EntryType.NOTION, DbEntry.EntrySource.NOTION),
    ],
)
def test_remote_indexers_pass_regenerate_and_delete_stale_flags(monkeypatch, processor, file_type, source):
    instance = object.__new__(processor)
    captured = {}

    def fake_update_embeddings(user, entries, entry_type, entry_source, **kwargs):
        captured.update(entry_type=entry_type, entry_source=entry_source, **kwargs)
        return 0, 0

    instance.update_embeddings = fake_update_embeddings
    instance.update_entries_with_ids([], user=SimpleNamespace(id=1), regenerate=True)

    assert captured["entry_type"] == file_type
    assert captured["entry_source"] == source
    assert captured["regenerate"] is True
    assert captured["delete_stale_entries"] is True


@pytest.mark.parametrize("processor", [GithubToEntries, NotionToEntries])
def test_remote_indexers_forward_regenerate_from_process(monkeypatch, processor):
    instance = object.__new__(processor)
    captured = {}
    instance.session = SimpleNamespace(
        post=lambda *args, **kwargs: SimpleNamespace(json=lambda: {"results": [], "has_more": False})
    )
    instance.body_params = {"page_size": 100}
    instance.config = SimpleNamespace(pat_token=None, repos=[])
    if processor is GithubToEntries:
        monkeypatch.setattr(instance, "process_repo", lambda repo: [])
    instance.update_entries_with_ids = lambda entries, user=None, regenerate=False: (
        captured.update(regenerate=regenerate) or (0, 0)
    )

    instance.process({}, user=SimpleNamespace(), regenerate=True)

    assert captured["regenerate"] is True
