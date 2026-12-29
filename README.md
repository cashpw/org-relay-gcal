# org-relay-gcal

`org-relay-gcal` connects Google Calendar API v3 to Org-mode through
[`org-relay`](https://github.com/cashpw/org-relay) for two-way calendar sync.

- View, edit, create, and cancel Google Calendar events directly in your Org
  files and Org Agenda over a rolling day window
- Expand recurring meetings server-side so individual occurrences appear in Org
  Agenda with zero `RRULE` logic in Emacs, while older headings stay untouched
- Opt into pull-only mode with `:read-only t` or map location, event link, and
  video conference URL metadata onto Org properties
- Supply OAuth2 bearer access tokens via a zero-argument function so secrets
  and token refresh flows stay outside the plugin

## Usage

Install `org-relay` and `org-relay-gcal`, then register a Google Calendar
source after `org-relay` loads:

```elisp
(use-package org-relay-gcal
  :after org-relay
  :config
  (add-to-list
   'org-relay-sources
   (org-relay-source-create
    :name 'gcal
    :backend (org-relay-gcal-create
              :token (lambda () (getenv "GCAL_ACCESS_TOKEN")))
    :target "~/org/calendar.org")))
```

Pass `:token` as a zero-argument function reading `getenv`, `auth-source`, or a
token-refresh command so access tokens stay out of your init file and printed
struct values.

Run `M-x org-relay-dry-run` to preview planned imports and updates before
modifying files, then run `M-x org-relay-sync-all` to sync. To sync
`:LOCATION:` or `:CONFERENCE_URL:` properties alongside the defaults, add
`:owned-fields '(title start end body location)` and
`:map '(:properties ((location . "LOCATION") (conference-url . "CONFERENCE_URL")))`.
See [`org-relay`](https://github.com/cashpw/org-relay) for the full command
list and optional `org-trigger-hook` wiring.

### Backend options

| Option | Default | Behavior |
| :--- | :--- | :--- |
| `:token` | required | OAuth2 bearer access token string or zero-argument function returning one |
| `:calendar-id` | `"primary"` | Google Calendar ID to sync (register one source per calendar) |
| `:days-back` | `7` | Non-negative integer days before today for the rolling window start |
| `:days-forward` | `30` | Non-negative integer days after today for the rolling window end |
| `:event-types` | `'("default" "outOfOffice" "fromGmail")` | List of Google `eventType` values sent as `eventTypes=` params, or `nil` for all types |
| `:read-only` | `nil` | When non-nil, marks the backend read-only and skips remote writes |

## Requirements

- GNU Emacs 29.1 or newer
- `org-relay` 0.1.0 or newer
- `plz` 0.9 or newer (lazy-loaded on the first HTTP request)
- A Google Calendar API v3 OAuth2 bearer access token (external to this package)

## Implementation notes

- Pulls paginate `GET /calendars/{id}/events` with `singleEvents=true`,
  `showDeleted=true`, and local-midnight DST-safe `[timeMin, timeMax)` bounds,
  returning `:delta` so aged-out Org headings stay untouched with zero extra
  `GET` calls
- A disposable `:seen` cursor tracks active in-window `(id start-epoch end-epoch)`
  bounds and reconciles up to 25 vanished in-window events per pull via `GET`,
  carrying overflow tuples forward so bulk deletions converge over consecutive
  syncs
- Events map to non-TODO Org headings (`owned-fields` defaults to
  `(title start end body)`), populating `status` for read-only import filtering
  (declined and cancelled invites are skipped by default) and scalar `location`,
  `html-link`, and `conference-url` in item `extras`
- Non-organizer events, locked events, non-`"default"` event types, and
  `reader`/`freeBusyReader` calendars mark `read-only-fields` as `:all`
- All writes pass `sendUpdates=none`; partial updates send `If-Match` with
  Google's verbatim `etag`, preserve prior timed duration when Org drops an end
  time (such as after `C-c C-s`), and send explicit JSON `null` keys on `PATCH`
  when switching between all-day and timed events
- Deleting a standalone event sends `DELETE`; deleting a single recurring
  instance (detected from `recurringEventId` via `GET`) sends `PATCH` with
  `{"status":"cancelled"}`

## Development

Run lint and offline ERT tests without `plz` on `load-path`:

```sh
make check ORG_RELAY_DIR=../org-relay
```

Run the full check with `package-lint` and the `plz` adapter tests:

```sh
make check \
  ORG_RELAY_DIR=../org-relay \
  PLZ_DIR=/path/to/plz \
  PACKAGE_LINT_DIR=/path/to/package-lint
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
