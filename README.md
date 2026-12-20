<p align="center"><img src="https://assets.khoj.dev/khoj-logo-sideways-1200x540.png" width="230" alt="Khoj Logo"></p>

<div align="center">

[![test](https://github.com/khoj-ai/khoj/actions/workflows/test.yml/badge.svg)](https://github.com/khoj-ai/khoj/actions/workflows/test.yml)
[![docker](https://github.com/khoj-ai/khoj/actions/workflows/dockerize.yml/badge.svg)](https://github.com/khoj-ai/khoj/pkgs/container/khoj)
[![pypi](https://github.com/khoj-ai/khoj/actions/workflows/pypi.yml/badge.svg)](https://pypi.org/project/khoj/)
[![discord](https://img.shields.io/discord/1112065956647284756?style=plastic&label=discord)](https://discord.gg/BDgyabRM6e)

</div>

<div align="center">
<b>Your private AI second brain</b>
</div>

<br />

<div align="center">

[📑 Docs](https://docs.khoj.dev)
<span>&nbsp;&nbsp;•&nbsp;&nbsp;</span>
[🌐 Website](https://khoj.dev)
<span>&nbsp;&nbsp;•&nbsp;&nbsp;</span>
[💬 Discord](https://discord.gg/BDgyabRM6e)
<span>&nbsp;&nbsp;•&nbsp;&nbsp;</span>
[✍🏽 Blog](https://blog.khoj.dev)

<a href="https://trendshift.io/repositories/10318" target="_blank"><img src="https://trendshift.io/api/badge/repositories/10318" alt="khoj-ai%2Fkhoj | Trendshift" style="width: 250px; height: 55px;" width="250" height="55"/></a>

</div>

***

> **Project status:** Khoj is in **maintenance mode** (see [Contributing](#contributing)).
> For our actively developed, open-source AI coworker that runs locally on your computer, check out 🌶️ **[Pipali](https://pipali.ai)** ([GitHub](https://github.com/khoj-ai/pipali)).

***

## Overview

[Khoj](https://khoj.dev) is a personal AI app to interact with your knowledge base and the web. It smoothly scales up from an on-device personal AI to a cloud-scale multi-user AI.

- **Use any LLM**: connect cloud models (OpenAI, Anthropic, Gemini, DeepSeek) or run local/open models via Ollama, LM Studio, vLLM, or any OpenAI-compatible API.
- **Grounded in your knowledge**: index and search Markdown, Org-mode, PDF, Word, Notion, GitHub repositories, and images alongside live web search and webpage reading.
- **Multi-step research & custom agents**: create agents with custom personas, knowledge bases, chat models, and tools (including MCP servers), or run deep research loops over your notes and the web.
- **Automations & voice**: schedule recurring research briefings delivered to your inbox (via your own SMTP server or Resend), generate images, and chat by voice.
- **Use where you work**: connect from your Browser, [Obsidian](https://docs.khoj.dev/clients/obsidian) or [Emacs](https://docs.khoj.dev/clients/emacs).
- **Flexible self-hosted auth**: run single-user in `--anonymous-mode`, or enable multi-user sign-in with Google OAuth, generic OpenID Connect (OIDC), or email magic links over SMTP.

## Quick Start (Self-Host)

### Docker (Recommended)

```bash
mkdir ~/.khoj && cd ~/.khoj
wget https://raw.githubusercontent.com/khoj-ai/khoj/master/docker-compose.yml
# Edit docker-compose.yml to set KHOJ_ADMIN_PASSWORD and your LLM API key(s)
docker compose up
```

Then open `http://localhost:42110` in your browser (and `/server/admin` to configure models, auth, and tools).

### Pip

Requires **Python 3.11.5 – 3.12** and PostgreSQL with `pgvector`:

```bash
pip install khoj
khoj --anonymous-mode
```

For full setup instructions, including Ollama, LM Studio, SMTP, OIDC, and Postgres configuration, see the [Self-Hosting Guide](https://docs.khoj.dev/get-started/setup).

## See it in action

![demo_chat](https://github.com/khoj-ai/khoj/blob/master/documentation/assets/img/quadratic_equation_khoj_web.gif?raw=true)

Explore the full list of capabilities in the [Feature Docs](https://docs.khoj.dev/category/features).

## FAQ

**Is Khoj Cloud still available?**
No — Khoj is self-hosted only. If you want an actively developed local AI coworker, check out [Pipali](https://pipali.ai).

**What documents can Khoj read?**
Markdown, Org-mode, PDF, Word (`.docx`), Notion, GitHub repositories, and images.

**Which models does Khoj support?**
OpenAI, Anthropic, Google Gemini, DeepSeek, local models via Ollama / LM Studio / vLLM, and any OpenAI-compatible API endpoint.

**How do I set up multi-user authentication?**
Khoj supports Google OAuth, generic OpenID Connect (OIDC), and email magic links via your own SMTP server or Resend. See the [Authentication Guide](https://docs.khoj.dev/advanced/authentication).

**Where can I ask questions or get help?**
Join our [Discord](https://discord.gg/BDgyabRM6e) or open a thread in [GitHub Discussions](https://github.com/khoj-ai/khoj/discussions).

## Contributing

Khoj is in **maintenance mode**. Only bug fixes and targeted, high-value feature requests are being entertained.

Before opening a pull request, read [CONTRIBUTING.md](CONTRIBUTING.md) — PRs must link an open, triaged issue approved by a maintainer, or they are automatically closed. For local setup, see the [Development Guide](https://docs.khoj.dev/contributing/development).

## Contributors

Cheers to our awesome contributors! 🎉

<a href="https://github.com/khoj-ai/khoj/graphs/contributors">
  <img src="https://contrib.rocks/image?repo=khoj-ai/khoj" />
</a>

Made with [contrib.rocks](https://contrib.rocks).
