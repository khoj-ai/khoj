import pytest
import resend

from khoj.routers import email


@pytest.fixture(autouse=True)
def resend_sent(monkeypatch):
    "Fake the Resend API, disabled by default, and collect emails sent via it"
    sent = []
    monkeypatch.setattr(email, "RESEND_API_KEY", None)
    monkeypatch.setattr(resend.Emails, "send", lambda params: sent.append(params))
    return sent


@pytest.fixture
def smtp_configured(settings):
    settings.EMAIL_HOST = "smtp.example.com"
    settings.DEFAULT_FROM_EMAIL = "khoj@example.com"


@pytest.mark.asyncio
async def test_magic_link_email_sent_via_smtp_over_resend(smtp_configured, resend_sent, mailoutbox, monkeypatch):
    # Arrange
    monkeypatch.setattr(email, "RESEND_API_KEY", "re_test")

    # Act
    await email.send_magic_link_email("user@example.com", "123456", "https://khoj.example.com/")

    # Assert
    assert resend_sent == []
    assert len(mailoutbox) == 1
    assert mailoutbox[0].to == ["user@example.com"]
    assert mailoutbox[0].from_email == "khoj@example.com"
    assert "123456" in mailoutbox[0].body
    assert "https://khoj.example.com/auth/magic?code=123456" in mailoutbox[0].alternatives[0][0]


def test_automation_email_sent_via_smtp(smtp_configured, mailoutbox):
    # Act
    email.send_task_email("User", "user@example.com", "Weather today?", "Sunny", "Daily weather")

    # Assert
    assert len(mailoutbox) == 1
    assert mailoutbox[0].to == ["user@example.com"]
    assert mailoutbox[0].subject == "✨ Daily weather"
    assert "Sunny" in mailoutbox[0].body


@pytest.mark.asyncio
async def test_feedback_email_not_sent_via_smtp(smtp_configured, resend_sent, mailoutbox):
    # Act
    await email.send_query_feedback("query", "response", "positive", "user@example.com")

    # Assert
    assert mailoutbox == []
    assert resend_sent == []
