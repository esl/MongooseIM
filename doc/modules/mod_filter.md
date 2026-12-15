# mod_filter

## Module Description

Filters messages, presence and IQ stanzas sent by local users using rules configured per [host type](../configuration/general.md#generalhost_types).
Filtering also applies to stanzas sent through the GraphQL API on behalf of local users.

## Options

This module has a single top-level option, specifying a list of rules applied to each stanza sent by a local user.

### `modules.mod_filter.rules`

* **Syntax:** array of tables
* **Default:** `[]` (allow all)

Rules are checked in order; the first matching rule determines the action.
If no rule matches, the stanza is allowed.

Each `[[modules.mod_filter.rules]]` table specifies an action and optional conditions.

### `modules.mod_filter.rules.action`

* **Syntax:** string, one of `"allow"`, `"deny"`
* **Default:** no default, this option is mandatory
* **Example:** `action = "deny"`

Allow or block the stanza when the rule matches.
On denial, the module generates a [`service-unavailable`](https://www.rfc-editor.org/rfc/rfc6120.html#section-8.3.3.19) error, except for error stanzas and IQ results.

### Conditions

A rule matches when both requirements are satisfied:

1. Every specified condition is satisfied by the stanza being evaluated.
2. [Named capture groups](https://www.erlang.org/doc/apps/stdlib/re.html#module-named-capture-groups) with the same name capture exactly the same value within the rule.

A rule with no conditions always matches.

In shared JID option paths, `*` stands for either `sender` or `recipient`.
JID conditions match normalized JID parts.
The `host_type` and `server_type` conditions are available only under `recipient`.

!!! Tip "Regular expressions"
    Regular expressions use [Erlang `re` syntax](https://www.erlang.org/doc/apps/stdlib/re.html#module-perl-like-regular-expression-syntax). Use `^` and `$` for whole-field matching.
    Only the first match of each regular expression is used.
    Invalid expressions cause a configuration error.
    In TOML double-quoted strings, escape backslashes: `"\\."` matches a literal dot.

#### `modules.mod_filter.rules.stanza_name`

* **Syntax:** string, one of `"message"`, `"presence"`, `"iq"`
* **Default:** not set (match any stanza name)
* **Example:** `stanza_name = "message"`

Restrict the rule to a specific stanza name.

#### `modules.mod_filter.rules.*.user`

* **Syntax:** string
* **Example:** `sender.user = "alice"`

Match the exact localpart. `recipient.user = ""` matches a server JID.

#### `modules.mod_filter.rules.*.server`

* **Syntax:** string
* **Example:** `recipient.server = "example.com"`

Match the exact domain.

#### `modules.mod_filter.rules.*.resource`

* **Syntax:** string
* **Example:** `sender.resource = "mobile"`

Match the exact resource. An empty string matches a bare JID.

#### `modules.mod_filter.rules.*.user_regexp`

* **Syntax:** string, regular expression
* **Example:** `sender.user_regexp = "^alice_"`

Match the localpart against a regular expression.

#### `modules.mod_filter.rules.*.server_regexp`

* **Syntax:** string, regular expression
* **Example:** `recipient.server_regexp = "^example[.]com$"`

Match the domain against a regular expression.

#### `modules.mod_filter.rules.*.resource_regexp`

* **Syntax:** string, regular expression
* **Example:** `recipient.resource_regexp = "^res[0-9]+$"`

Match the resource against a regular expression.

#### `modules.mod_filter.rules.recipient.host_type`

* **Syntax:** non-empty string
* **Example:** `recipient.host_type = "messaging"`

Match the exact host type of the recipient domain or registered subdomain.

#### `modules.mod_filter.rules.recipient.server_type`

* **Syntax:** string, one of `"component"`, `"subdomain"`, `"domain"`, `"other"`
* **Example:** `recipient.server_type = "component"`

Match the classification of the recipient domain:

* `"component"`: an [external XMPP component](../listeners/listen-components.md), including [subdomain components](../listeners/listen-components.md#custom-extension-to-the-protocol).
* `"subdomain"`: a server-hosted subdomain service, such as [MUC Light](mod_muc_light.md).
* `"domain"`: a local XMPP domain.
* `"other"`: any other domain, including unregistered or remote domains.

## Example Configuration

These are alternative rule sets.

### Whitelist

Allow selected traffic for `alice_*` and `bob_*` users (with a non-empty suffix), then deny everything else:

```toml
# alice_* and bob_* users on the same domain, including self-addressed stanzas.
[[modules.mod_filter.rules]]
  sender.user_regexp = "^(?:alice|bob)_.+$"
  recipient.user_regexp = "^(?:alice|bob)_.+$"
  sender.server_regexp = "^(?<server>.+)$"
  recipient.server_regexp = "^(?<server>.+)$"
  action = "allow"

# alice_* and bob_* users can send to their own server.
[[modules.mod_filter.rules]]
  sender.user_regexp = "^(?:alice|bob)_.+$"
  sender.server_regexp = "^(?<server>.+)$"
  recipient.server_regexp = "^(?<server>.+)$"
  recipient.user = ""
  action = "allow"

# alice_* and bob_* users can send to components one level below their own domain.
[[modules.mod_filter.rules]]
  sender.user_regexp = "^(?:alice|bob)_.+$"
  sender.server_regexp = "^(?<server>.+)$"
  recipient.server_regexp = "[.](?<server>.+)$"
  recipient.server_type = "component"
  action = "allow"

# Deny all remaining traffic.
[[modules.mod_filter.rules]]
  action = "deny"
```

### Blacklist

Block messages from resource `res1` at `example.com` to local domains.
All other traffic is allowed:

```toml
[[modules.mod_filter.rules]]
  stanza_name = "message"
  sender.server = "example.com"
  sender.resource = "res1"
  recipient.server_type = "domain"
  action = "deny"
```
