## Module Description

`mod_scheduled_messages` lets users schedule messages to be sent later (for example, 'send this at 09:00 tomorrow').

Scheduling runs on the server rather than on the user's device, so messages are still delivered at the chosen time even if the app is closed or the phone is offline. The client creates, lists, reschedules, or cancels scheduled messages, while the server stores them in a queue (`rdbms` or `mnesia`) and sends them when they are due.

### How It Works

```
mod_scheduled_messages_sup            one per host type (one_for_one)
├── mod_scheduled_messages_ticker     one per node: checks for due messages every `tick_ms`
└── mod_scheduled_messages_worker ×N  N = `workers`: sends messages, grouped by {user, conversation}
```

* **Persistent queue:** Pending messages are stored in the database (`rdbms` or `mnesia`), not in memory. Restarting a node or the module does not lose scheduled messages.
* **Safe across multiple nodes:** When a node claims due messages, it marks them as `sending` inside an atomic transaction (`FOR UPDATE SKIP LOCKED` in PostgreSQL, or a Mnesia transaction). Other nodes skip already-claimed messages. If a worker or node crashes mid-send, any message stuck in `sending` for more than 2 minutes is automatically returned to `pending`.
* **Ordered per chat, parallel across chats:** Messages for the same `{user, conversation}` always go to the same worker so they are sent in order, while different chats are sent in parallel.
* **Standard message pipeline:** Messages are dispatched through `mongoose_stanza_api:send_stanza/3` (using a synthetic client session). This means MAM (message archiving), inbox, message carbons, push notifications, and other hooks handle them just like normal messages. Each message gets a fresh `id`, `origin-id`, and archive timestamp when it is actually sent.
* **Private until sent:** Recipients see nothing until the scheduled time arrives. The sender's other online sessions receive lightweight, body-less headline events so their UI stays in sync.
* **Automatic retries:** If sending fails, the worker retries up to 3 attempts total (waiting 30 seconds between attempts). If it still fails, the message is marked `failed` and the sender is notified.

### Hooks and Privacy

| Hook | Purpose |
| ---- | ------- |
| `user_send_iq` (50) | Handles `erlang-solutions.com:xmpp:scheduled-messages:0` IQs |
| `remove_user` (50) | Deletes all scheduled messages when a user account is removed |

Privacy and blocking rules (`mod_privacy` / `mod_blocking`) are checked both when a message is scheduled and again right before it is sent. If a recipient is blocked after scheduling, the message is not delivered.

### Limits

* **Pending limit:** Maximum `max_pending_per_user` pending messages per user (`resource-constraint` error if exceeded).
* **Time window:** `at` can be up to 366 days in the future (`bad-request` if further). If `at` is less than 60 seconds ahead, the message is sent right away.
* **Payload size:** Message payload cannot exceed 64 KiB (`not-acceptable` error).

## Options

### `modules.mod_scheduled_messages.backend`
* **Syntax:** `rdbms` or `mnesia` — **Default:** `rdbms`

Storage backend used to persist scheduled messages.

### `modules.mod_scheduled_messages.tick_ms`
* **Syntax:** positive integer — **Default:** `5000`

How often (in milliseconds) each node checks for due messages.

### `modules.mod_scheduled_messages.workers`
* **Syntax:** positive integer — **Default:** `8`

Number of worker processes per node that dispatch due messages. Increase this if you see `scheduled_row_late` warnings (dispatch lag over 30 seconds) in the logs.

### `modules.mod_scheduled_messages.batch_size`
* **Syntax:** positive integer — **Default:** `200`

Maximum number of rows claimed per query. If a batch comes back full, the ticker keeps claiming (up to 25 rounds per tick) so large spikes at round hours are drained quickly.

### `modules.mod_scheduled_messages.max_pending_per_user`
* **Syntax:** positive integer — **Default:** `200`

Maximum number of pending scheduled messages allowed per user.

### `modules.mod_scheduled_messages.retention_days`
* **Syntax:** positive integer — **Default:** `90`

How many days sent messages are kept before being cleaned up. The ticker purges expired `sent` rows once an hour (up to 20 batches of 1,000 rows).

## Example Configuration

```toml
[modules.mod_scheduled_messages]
  backend = "rdbms"
  tick_ms = 5000
  workers = 8
```

## Database

When using the `rdbms` backend, create the `scheduled_messages` table and its indexes from `priv/pg.sql`, `priv/mysql.sql`, or `priv/cockroachdb.sql`.

| Column | Description |
| ------ | ----------- |
| `id` | Unique schedule ID returned to the client |
| `host_type` | Host type of the sender |
| `user_jid` | Sender's bare JID |
| `conversation` | Recipient's or room's bare JID |
| `send_at` | Scheduled send time (epoch milliseconds, server clock) |
| `stanza` | Serialised `<message/>` child elements |
| `status` | Current state: `pending`, `sending`, `sent`, or `failed` |
| `attempts` | Number of delivery attempts made |
| `error` | Failure reason (if `status` is `failed`) |
| `claimed_by` | Node name that claimed the row |
| `claimed_at` | When the row was claimed (epoch milliseconds) |
| `sent_message_id` | Stanza ID assigned when the message was sent |
| `created_at` | Creation timestamp (epoch milliseconds) |
| `updated_at` | Last update timestamp (epoch milliseconds) |

## XMPP Protocol

All IQs use the `erlang-solutions.com:xmpp:scheduled-messages:0` namespace and are sent directly to the server (no `to` attribute on `<iq/>`). All `at` timestamps are in epoch milliseconds.

### Schedule a message

```xml
<iq type='set' id='s1'>
  <schedule xmlns='erlang-solutions.com:xmpp:scheduled-messages:0' to='bob@localhost' at='1788004800000'>
    <message><body>Good morning</body></message>
  </schedule>
</iq>

<iq type='result' id='s1'>
  <scheduled xmlns='erlang-solutions.com:xmpp:scheduled-messages:0' id='SCH' at='1788004800000'/>
</iq>
```

### Reschedule, cancel, or send immediately

```xml
<iq type='set'><reschedule xmlns='erlang-solutions.com:xmpp:scheduled-messages:0' id='SCH' at='1788008400000'/></iq>
<iq type='set'><cancel     xmlns='erlang-solutions.com:xmpp:scheduled-messages:0' id='SCH'/></iq>
<iq type='set'><send-now   xmlns='erlang-solutions.com:xmpp:scheduled-messages:0' id='SCH'/></iq>
```

### List scheduled messages

```xml
<!-- Omit `jid` to list all scheduled messages, or include it to filter by conversation -->
<iq type='get'><scheduled xmlns='erlang-solutions.com:xmpp:scheduled-messages:0' jid='bob@localhost'/></iq>

<iq type='result'>
  <scheduled xmlns='erlang-solutions.com:xmpp:scheduled-messages:0' jid='bob@localhost'>
    <item id='SCH' to='bob@localhost' at='1788004800000' status='pending'>
      <message><body>Good morning</body></message>
    </item>
  </scheduled>
</iq>
```

### Common errors

* `bad-request`: Missing recipient, empty message, or invalid `at` timestamp.
* `not-acceptable`: Message payload exceeds 64 KiB.
* `resource-constraint`: User reached `max_pending_per_user`.
* `forbidden`: User is not allowed to message the target.
* `item-not-found`: No matching scheduled message found.
* `conflict`: Message is no longer `pending` (for example, already `sending` or `sent`).

### Sync events (server → sender's sessions)

```xml
<message type='headline' from='alice@localhost' to='alice@localhost/web'>
  <scheduled-event xmlns='erlang-solutions.com:xmpp:scheduled-messages:0'
                   action='sent' id='SCH' to='bob@localhost'
                   at='1788004800000' message-id='MSG_ID'/>
</message>
```

* `action` can be `created`, `updated`, `cancelled` (sent to the user's other sessions, not the one that sent the IQ), `sent` (includes `message-id`), or `failed` (includes `reason`).

### Source Files

| File | Purpose |
| ---- | ------- |
| `src/scheduled_messages/mod_scheduled_messages.erl` | IQ protocol, hooks, and sync events |
| `src/scheduled_messages/mod_scheduled_messages_sup.erl`, `…_ticker.erl`, `…_worker.erl` | Supervision tree, polling loop, and message dispatch |
| `src/scheduled_messages/mod_scheduled_messages_backend.erl`, `…_mnesia.erl`, `…_rdbms.erl` | Storage backends |
