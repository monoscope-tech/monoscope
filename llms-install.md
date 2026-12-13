# Installing the Monoscope MCP server

Monoscope's MCP server is hosted, so there is nothing to download or build. It uses OAuth sign-in.

1. Add this server to the MCP settings (for Cline: `cline_mcp_settings.json`):

```json
{
  "mcpServers": {
    "monoscope": {
      "type": "streamableHttp",
      "url": "https://api.monoscope.tech/api/v1/mcp",
      "disabled": false,
      "autoApprove": []
    }
  }
}
```

2. The client opens a Monoscope sign-in and consent page. Sign in (or create a free account at
   https://app.monoscope.tech) and pick the project the agent may access.
3. If the client can't do OAuth, add `"headers": { "Authorization": "Bearer <MONOSCOPE_API_KEY>" }`.
   Create a key under **Settings → API keys**.
4. Verify: call the `whoami` tool. It returns the connected project. Then try `find_error_patterns`.

Self-hosted Monoscope: replace the URL with `https://<your-monoscope-host>/api/v1/mcp`.
Docs: https://monoscopehq.com/docs/ai/mcp/
