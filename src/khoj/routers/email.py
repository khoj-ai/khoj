import asyncio
import logging
import os
from urllib.parse import quote

import markdown_it
import resend
from django.conf import settings
from django.core.mail import send_mail
from django.utils.html import strip_tags
from jinja2 import Environment, FileSystemLoader

from khoj.utils.helpers import is_none_or_empty

logger = logging.getLogger(__name__)


RESEND_API_KEY = os.getenv("RESEND_API_KEY")
RESEND_AUDIENCE_ID = os.getenv("RESEND_AUDIENCE_ID")

static_files = os.path.join(settings.BASE_DIR, "static")
email_templates = os.path.join(settings.BASE_DIR, "interface", "email")

# Fallback to source email templates when static files are not collected (e.g. in tests)
env = Environment(loader=FileSystemLoader([static_files, email_templates]))

if RESEND_API_KEY:
    resend.api_key = RESEND_API_KEY
elif not settings.EMAIL_HOST:
    logger.warning("RESEND_API_KEY or EMAIL_HOST not set - email sending disabled")


def is_resend_enabled():
    return bool(RESEND_API_KEY)


def is_smtp_enabled():
    return bool(settings.EMAIL_HOST)


def is_user_email_enabled():
    "Check if sign in and automation emails can be sent to users"
    return is_smtp_enabled() or is_resend_enabled()


def send_user_email(to: str, subject: str, html_content: str, resend_sender: str):
    "Send email to user via SMTP, if configured. Else via Resend"
    if is_smtp_enabled():
        send_mail(subject, strip_tags(html_content), None, [to], html_message=html_content)
    else:
        resend.Emails.send({"sender": resend_sender, "to": to, "subject": subject, "html": html_content})


async def send_magic_link_email(email, unique_id, host):
    sign_in_link = f"{host}auth/magic?code={quote(unique_id)}&email={quote(email)}"

    if not is_user_email_enabled():
        logger.info(f"Email sending disabled. Share this sign-in link with the user: {sign_in_link}")
        return

    template = env.get_template("magic_link.html")

    html_content = template.render(link=sign_in_link, code=unique_id)

    await asyncio.to_thread(
        send_user_email,
        email,
        "Your login code to Khoj",
        html_content,
        os.environ.get("RESEND_EMAIL", "noreply@khoj.dev"),
    )


async def send_welcome_email(name, email):
    if not is_resend_enabled():
        logger.debug("Email sending disabled")
        return

    template = env.get_template("welcome.html")

    html_content = template.render(name=name if not is_none_or_empty(name) else "you")

    resend.Emails.send(
        {
            "sender": os.environ.get("RESEND_EMAIL", "team@khoj.dev"),
            "to": email,
            "subject": f"{name}, four ways to use Khoj" if name else "Four ways to use Khoj",
            "html": html_content,
        }
    )

    if not RESEND_AUDIENCE_ID:
        return

    contact_params = {
        "email": email,
        "audience_id": RESEND_AUDIENCE_ID,
    }

    if name:
        contact_params["first_name"] = name

    resend.Contacts.create(contact_params)


async def send_query_feedback(uquery, kquery, sentiment, user_email):
    if not is_resend_enabled():
        logger.debug(f"Sentiment: {sentiment}, Query: {uquery}, Khoj Response: {kquery}")
        return

    logger.info(f"Sending feedback email for query {uquery}")

    # render feedback email using feedback.html as template
    template = env.get_template("feedback.html")
    html_content = template.render(
        uquery=uquery if not is_none_or_empty(uquery) else "N/A",
        kquery=kquery if not is_none_or_empty(kquery) else "N/A",
        sentiment=sentiment if not is_none_or_empty(sentiment) else "N/A",
        user_email=user_email if not is_none_or_empty(user_email) else "N/A",
    )
    # send feedback to fixed account
    resend.Emails.send(
        {
            "sender": os.environ.get("RESEND_EMAIL", "noreply@khoj.dev"),
            "to": "team@khoj.dev",
            "subject": "User Feedback",
            "html": html_content,
        }
    )
    return {"message": "Sent Email"}


def send_task_email(name, email, query, result, subject, is_image=False):
    if not is_user_email_enabled():
        logger.debug("Email sending disabled")
        return

    logger.info(f"Sending email to {email} for task {subject}")

    template = env.get_template("task.html")

    if is_image:
        image = result.get("image")
        result = f"![{subject}]({image})"

    html_result = markdown_it.MarkdownIt().render(result)
    html_content = template.render(name=name, subject=subject, query=query, result=html_result)

    send_user_email(email, f"✨ {subject}", html_content, f"Khoj <{os.environ.get('RESEND_EMAIL', 'khoj@khoj.dev')}>")
