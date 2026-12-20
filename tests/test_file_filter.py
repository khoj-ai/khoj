# External Packages
import pytest

# Application Packages
from khoj.database.adapters import EntryAdapters
from khoj.database.models import Entry as DbEntry
from khoj.database.models import KhojUser
from khoj.search_filter.file_filter import FileFilter


# Mock Entry class for testing
class Entry:
    def __init__(self, compiled="", raw="", file=""):
        self.compiled = compiled
        self.raw = raw
        self.file = file


def test_can_filter_no_file_filter():
    # Arrange
    file_filter = FileFilter()
    q_with_no_filter = "head tail"

    # Act
    can_filter = file_filter.can_filter(q_with_no_filter)

    # Assert
    assert can_filter == False


def test_can_filter_non_existent_file():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head file:"nonexistent.org" tail'

    # Act
    can_filter = file_filter.can_filter(q_with_filter)

    # Assert
    assert can_filter == True


def test_can_filter_single_file_include():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head file:"file 1.org" tail'

    # Act
    can_filter = file_filter.can_filter(q_with_filter)

    # Assert
    assert can_filter == True


def test_can_filter_single_file_exclude():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head -file:"1.org" tail'

    # Act
    can_filter = file_filter.can_filter(q_with_filter)

    # Assert
    assert can_filter == True


def test_can_filter_file_with_regex_match():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head file:"*.org" tail'

    # Act
    can_filter = file_filter.can_filter(q_with_filter)

    # Assert
    assert can_filter == True


def test_can_filter_multiple_file_includes():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head tail file:"file 1.org" file:"file2.org"'

    # Act
    can_filter = file_filter.can_filter(q_with_filter)

    # Assert
    assert can_filter == True


def test_get_single_include_file_filter_terms():
    # Arrange
    file_filter = FileFilter()
    q_with_filter_terms = 'head tail file:"/path/to/dir/*.org"'

    # Act
    filter_terms = file_filter.get_filter_terms(q_with_filter_terms)

    # Assert
    assert filter_terms == ["/path/to/dir/*.org"]


def test_get_single_exclude_file_filter_terms():
    # Arrange
    file_filter = FileFilter()
    q_with_filter_terms = 'head tail -file:"file 1.org"'

    # Act
    filter_terms = file_filter.get_filter_terms(q_with_filter_terms)

    # Assert
    assert filter_terms == ["-file 1.org"]


def test_get_single_include_exclude_file_filter_terms():
    # Arrange
    file_filter = FileFilter()
    q_with_filter_terms = 'head tail -file:"file 1.org" file:"/path/to/dir/*.org"'

    # Act
    filter_terms = file_filter.get_filter_terms(q_with_filter_terms)

    # Assert
    assert filter_terms == ["/path/to/dir/*.org", "-file 1.org"]


def test_get_multiple_include_exclude_file_filter_terms():
    # Arrange
    file_filter = FileFilter()
    q_with_filter_terms = (
        'head -file:"file 1.org" file:"file 1.org" file:"/path/to/dir/.*.org" -file:"/path/to/dir/*.org" tail'
    )

    # Act
    filter_terms = file_filter.get_filter_terms(q_with_filter_terms)

    # Assert
    assert filter_terms == ["file 1.org", "/path/to/dir/.*.org", "-file 1.org", "-/path/to/dir/*.org"]


def test_defilter_no_file_filter():
    # Arrange
    file_filter = FileFilter()
    q_with_no_filter = "head tail"

    # Act
    defiltered = file_filter.defilter(q_with_no_filter)

    # Assert
    assert defiltered == "head tail"


def test_defilter_single_file_include():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head file:"file 1.org" tail'

    # Act
    defiltered = file_filter.defilter(q_with_filter)

    # Assert
    assert defiltered == "head tail"


def test_defilter_single_file_exclude():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head -file:"file 1.org" tail'

    # Act
    defiltered = file_filter.defilter(q_with_filter)

    # Assert
    assert defiltered == "head tail"


def test_defilter_mixed_include_exclude_file_filter():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head -file:"notes.org" file:"keep.org" tail'

    # Act
    defiltered = file_filter.defilter(q_with_filter)

    # Assert
    assert defiltered == "head tail"


def test_defilter_multiple_exclude_file_filter():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = 'head -file:"a.org" -file:"b.org" tail'

    # Act
    defiltered = file_filter.defilter(q_with_filter)

    # Assert
    assert defiltered == "head tail"


def test_defilter_exclude_file_filter_at_start_of_query():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = '-file:"only.org" tail'

    # Act
    defiltered = file_filter.defilter(q_with_filter)

    # Assert
    assert defiltered == "tail"


def test_defilter_only_file_filter():
    # Arrange
    file_filter = FileFilter()
    q_with_filter = '-file:"only.org"'

    # Act
    defiltered = file_filter.defilter(q_with_filter)

    # Assert
    assert defiltered == ""


@pytest.mark.django_db
def test_include_file_filter_matches_only_named_file(default_user: KhojUser):
    # Arrange
    arrange_db_entries(default_user)

    # Act
    by_name = EntryAdapters.apply_filters(default_user, 'budget file:"plan.md"')
    by_full_path = EntryAdapters.apply_filters(default_user, 'budget file:"/notes/plan.md"')

    # Assert
    assert sorted(by_name.values_list("file_path", flat=True)) == ["/notes/plan.md", "C:\\notes\\plan.md", "plan.md"]
    assert list(by_full_path.values_list("file_path", flat=True)) == ["/notes/plan.md"]


@pytest.mark.django_db
def test_exclude_file_filter_excludes_only_named_file(default_user: KhojUser):
    # Arrange
    arrange_db_entries(default_user)

    # Act
    entries = EntryAdapters.apply_filters(default_user, 'budget -file:"plan.md"')

    # Assert
    assert sorted(entries.values_list("file_path", flat=True)) == ["old plan.md", "plan.md.bak"]


@pytest.mark.django_db
def test_include_file_filter_with_glob_matches_similar_files(default_user: KhojUser):
    # Arrange
    arrange_db_entries(default_user)

    # Act
    entries = EntryAdapters.apply_filters(default_user, 'budget file:"*plan.md"')

    # Assert
    assert sorted(entries.values_list("file_path", flat=True)) == [
        "/notes/plan.md",
        "C:\\notes\\plan.md",
        "old plan.md",
        "plan.md",
    ]


def arrange_content():
    entries = [
        Entry(compiled="", raw="First Entry", file="file 1.org"),
        Entry(compiled="", raw="Second Entry", file="file2.org"),
        Entry(compiled="", raw="Third Entry", file="file 1.org"),
        Entry(compiled="", raw="Fourth Entry", file="file2.org"),
    ]

    return entries


def arrange_db_entries(user: KhojUser):
    DbEntry.objects.bulk_create(
        [
            DbEntry(
                user=user,
                embeddings=[0.0, 0.0, 0.0],
                raw=f"Garden budget in {file_path}",
                compiled=f"Garden budget in {file_path}",
                file_path=file_path,
                hashed_value=file_path,
            )
            for file_path in ["plan.md", "old plan.md", "plan.md.bak", "/notes/plan.md", "C:\\notes\\plan.md"]
        ]
    )
