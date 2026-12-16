# mod_invites

## Module Description

An implementation of what is known as [Great Invitations](https://blog.prosody.im/great-invitations/) and is present today in most modern clients. In more technical terms this module implements [XEP-0379: Pre-Authenticated Roster Subscription](https://xmpp.org/extensions/xep-0379.html), [XEP-0401: Ad-hoc Account Invitation Generation](https://xmpp.org/extensions/xep-0401.html) and [XEP-0445: Pre-Authenticated In-Band Registration](https://xmpp.org/extensions/xep-0445.html). It allows you to create invites for account creation, pre-authenticated roster subscriptions as well as password reset tokens. This is done by adding new commands/API calls as well as [Adhoc commands](https://xmpp.org/extensions/xep-0050.html).

## Options

### `modules.mod_invites.access_create_account`
* **Syntax:** string
* **Default:** `"none"`
* **Example:** `access_create_account = "all"`

An ACL which tells who's allowed to generate account creation invites. Note that admins are always allowed to create them.

### `modules.mod_invites.backend`
* **Syntax:** string, one of `"mnesia"`, `"rdbms"`
* **Default:** `"rdbms"`
* **Example:** `backend = "rdbms"`

Where to store persistent data.

### `modules.mod_invites.max_invites`
* **Syntax:** non-negative integer or `infinity`
* **Default:** `infinity`
* **Example:** `max_invites = 5`

Number of invites a regular account matching the `access_create_account` ACL is allowed to issue. Note that this limit does not apply to user invitations for preauthenticated roster subscriptions. If the issuing account matches the ACL there will always be a "ibr=y" suffix, indicating that account creation *might* be possible, but is not guaranteed. In case `max_invites` is exceeded, trying to register using a user invitation will fail.

### `modules.mod_invites.token_expire_seconds`
* **Syntax:** non-negative integer or `infinity`
* **Default:** `5 * 86400`
* **Example:** `token_expire_seconds = 3600`

Seconds after which an invite expires.

## Example Configuration

```toml
[modules.mod_invites]
  backend = "rdbms"
  token_expire_seconds = 86400
  max_invites = 5000
  access_create_account = "all"
```

## List of New Commands and API calls

* cleanupExpired
* deleteInviteByToken
* expireInviteByToken
* expireTokens
* generateInvite
* generateResetToken
* listInvites

Use `mongooseimctl invites` to get detailed descriptions.
