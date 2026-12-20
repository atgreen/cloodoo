# MCP endpoint

The sync server serves a [Model Context Protocol](https://modelcontextprotocol.io)
endpoint, so remote AI agents can read and edit your TODOs.

- **URL:** `https://<hostname>/mcp` (the sync server's HTTPS port, 443)
- **Transport:** Streamable HTTP, stateless. Replies are plain JSON, never SSE.
- **Auth:** `Authorization: Bearer <token>`. A missing or bad token gets `401`.
- **Protocol versions:** 2025-06-18, 2025-03-26, 2024-11-05

Each token belongs to one user. Every tool sees and changes only that user's
TODOs. Writes are pushed to the user's connected devices at once, like any
sync change.

## Tokens

```sh
cloodoo token create anthony --name muse --host cloodoo.example.org
cloodoo token list
cloodoo token revoke 3
```

The server shows the token once and stores only its SHA-256 hash.
`token list` shows when each token was last used.

## Tools

| Tool | What it does |
|---|---|
| `list_todos` | Open TODOs by default. Filter by `status` (`open`, `all`, or one status), `tag`, `query` (text in title or description), `limit`. |
| `get_todo` | One TODO by `id`. |
| `add_todo` | `title` is required. Optional: `description`, `priority`, `scheduled_date`, `due_date`, `tags`, `url`, `repeat_interval` + `repeat_unit`. |
| `update_todo` | Changes only the fields you give. `null` or `""` clears a field. Can also set `status`. |
| `complete_todo` | Marks the TODO done. A repeating TODO moves to its next occurrence instead. |
| `delete_todo` | Moves the TODO to the trash, where the TUI can restore it. |
| `list_lists` | The user's lists (Groceries and any others), with sections and open/total item counts. |
| `get_list` | A list's items by `list` (name or id). `include_checked` defaults to true. |
| `add_list_item` | `list` and `title` are required; `notes` is optional. cloodoo's LLM picks the section; a `section` you pass is used only when the LLM can't. An item with the same title is reused (and unchecked) instead of being added twice. |
| `sort_list` | Re-sorts every item on a list (checked ones too) into the section cloodoo's LLM picks. Returns the items that moved. |
| `update_list_item` | Check off (`checked`), uncheck, or edit `title`, `section`, `notes` by item `id`. |
| `remove_list_item` | Takes an item off its list. |

Dates are `YYYY-MM-DD`. Input also accepts RFC 3339, `today`, `tomorrow`
and weekday names.

## Try it

```sh
curl -s https://cloodoo.example.org/mcp \
  -H "Authorization: Bearer $TOKEN" -H 'Content-Type: application/json' \
  -d '{"jsonrpc":"2.0","id":1,"method":"tools/call",
       "params":{"name":"list_todos","arguments":{"limit":5}}}'
```
