# FreeAITokens
:::info
This is only helpful for self-hosted users. If you're using [Khoj Cloud](https://app.khoj.dev), you're limited to our first-party models.
:::

[FreeAITokens](https://github.com/timchosen/freeaitokens) is an open-source (MIT) local gateway that exposes the free tiers of many AI providers through one OpenAI compatible API, using your own keys plus some providers that need no key. It picks a free model for each request and moves to another when one runs out.

## Setup
1. Add free provider keys (some providers need none), then start the gateway. It prints a local token
   ```bash
   npx freeaitokens add
   npx freeaitokens
   ```
2. Create a new [AI Model API](http://localhost:42110/server/admin/database/aimodelapi/add) on your Khoj admin panel
   - **Name**: `freeaitokens`
   - **Api Key**: *the local token printed in step 1*
   - **Api Base Url**: `http://127.0.0.1:4949/v1`
     If Khoj runs in Docker on macOS or Windows, use `http://host.docker.internal:4949/v1`
3. Create a new [Chat Model](http://localhost:42110/server/admin/database/chatmodel/add) on your Khoj admin panel.
   - **Name**: `free`
   - **Model Type**: `Openai`
   - **Ai Model Api**: *the freeaitokens Ai Model API you created in step 2*
   - **Max prompt size**: `20000`
   - **Tokenizer**: *Do not set*
4. Go to [your config](http://localhost:42110/settings) and select the model you just created in the chat model dropdown.

## Notes
- Khoj uses [json mode](https://platform.openai.com/docs/guides/structured-outputs#json-mode) extensively. The gateway passes json mode on to the provider, and support varies by provider. If you see errors, use the id of a provider that supports it (for example `groq`) as the Chat Model name.
- The gateway listens on `127.0.0.1` only. With Docker on Linux, Khoj needs host networking to reach it.
- Providers that need no key can be used even after you add keys. Some free tiers may train on prompts and answers (Kilo Gateway, which needs no key, is one), so check the providers' terms before sending anything sensitive.
