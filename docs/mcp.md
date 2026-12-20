# Inspect a world and preview edits over MCP

Run `ametsuchi mcp WORLD.json` as a local stdio server. The process loads one world at startup. Every edit proposal runs in memory against that world.

In a host that uses an `mcpServers` configuration, give the server the absolute paths to the executable and the world file. On Windows, point `command` to `ametsuchi.exe` and escape backslashes in JSON.

```json
{
  "mcpServers": {
    "ametsuchi": {
      "command": "/absolute/path/to/ametsuchi",
      "args": ["mcp", "/absolute/path/to/world.json"]
    }
  }
}
```

Restart the server to load a different or newly saved world. The server exchanges one UTF-8 JSON-RPC message per line, with a 1 MiB limit per incoming message. It supports `server/discover` in MCP 2026-07-28 and the `initialize` handshake in MCP 2025-11-25 and 2025-06-18. [MCP stdio specification](https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/stdio) · [Legacy initialization](https://modelcontextprotocol.io/specification/2025-11-25/basic/lifecycle)

## Tools

`tools/list` describes the argument schemas. Coordinates are `[x, y, z]` in metres with Y up. Angles are in radians.

| Tool | Arguments | What it returns |
| --- | --- | --- |
| `inspect` | Optional `id` | A world summary or details about the node or part named by `id`. |
| `query` | `lower`, `upper`, optional `tag`, `limit`, `offset` | Parts overlapping the box. `limit` defaults to 100 and accepts up to 1,000. Use `offset` to continue through the results. |
| `probe` | `at` | A spatial reading at a point. |
| `sight` | `from`, `to` | Visibility along one segment and the first blocker if present. |
| `preview_edits` | `edits` | The world produced by applying an ordered array of version 1 edits in memory. |
| `compare` | `edits`, optional `at` | The changes between the loaded world and the proposal, with a probe in both worlds when `at` is supplied. |

Successful calls return an object in `structuredContent` and the same JSON in a text block. A rejected proposal returns a tool error with the validation message.

## Try an edit at a specific point

Use `query` to find a part in the area you want to edit. Copy its `id` if you want to retouch just that part, or its `owner` if you want to move the source node and its generated parts. The example world places `platform` with its base at Y = 0 and its top at Y = 1. Pass these arguments to `compare` to test what happens at Y = 1.25 when you raise the platform by half a metre. The `offset` is in the part's local frame. [World and edit JSON](format.md)

```json
{
  "edits": [
    {"op": "retouch", "target": "platform", "offset": [0, 0.5, 0]}
  ],
  "at": [0, 1.25, 0]
}
```

Call `preview_edits` with the same `edits` to retrieve the proposal and candidate world. Save its `structuredContent` as `proposal.json` and run `ametsuchi apply WORLD.json proposal.json revised.json` to save the candidate as a new world.
