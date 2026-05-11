VIBE-CODED EXPERIMENTAL - Not Meant for Actual Use ***



# gadt-servant-demo

Plain-cabal demo of the **GADT-on-top, servant-in-the-middle, handler-at-the-bottom** architecture. No Obelisk, no Nix. Just `cabal run`.

Shows how the **wire shape** (servant API) can diverge from the **GADT arg shape** (application interface) — the dispatcher modules do the translation. Application code and handlers never see the wire.

## What this demonstrates

Five operations, each chosen to show a different GADT → wire transformation:

| Operation | GADT shape | Wire shape | Transformation |
|---|---|---|---|
| `GetVideo`        | `VideoId → Maybe Quality → ...`               | `GET /videos/:id?quality=...`              | Capture + QueryParam (1:1) |
| `UpdateProfile`   | `UserId → Text → Email → ...`                 | `PUT /users/:id` + `UpdateProfilePayload` body | Capture + **args combined into body record** |
| `SearchUsers`     | `Maybe Text → Maybe Email → Int → ...`        | `GET /users/search?q=&email=&limit=`       | Multiple QueryParams (1:1) |
| `CreateTodo`      | `NewTodo → ...`                                | `POST /todos` body=NewTodo                 | 1:1 record body |
| `StreamLogs`      | `Maybe Severity → ... (SourceIO LogEntry)`    | `GET /logs/stream?severity=...` `StreamGet NewlineFraming JSON` | **Streaming response** |

All routes require a bearer token via `Header "Authorization" Text`, validated by a wrapper that hands the handler a validated `User`.

## File map

```
gadt-servant-demo/
├── gadt-servant-demo.cabal       cabal package definition
├── cabal.project
├── README.md
│
├── src/
│   ├── Common/
│   │   ├── Schema.hs             domain types (User, VideoInfo, LogEntry, …)
│   │   ├── HttpRequest.hs        ← THE GADT (the application interface)
│   │   └── HttpApi.hs            ← THE SERVANT API (the wire interface)
│   ├── Server/
│   │   ├── Auth.hs               withAuth :: Maybe Text -> (User -> Handler a) -> Handler a
│   │   ├── Handlers.hs           plain handler functions (no servant import)
│   │   └── Dispatch.hs           ← THE BACKEND DISPATCHER (servant + auth + handlers)
│   └── Client/
│       └── Dispatch.hs           ← THE CLIENT DISPATCHER (GADT → ClientM)
│
└── app/
    ├── ServerMain.hs             starts Warp on :8080
    └── ClientMain.hs             exercises every endpoint via the GADT
```

## Read order

1. **`src/Common/HttpRequest.hs`** — the GADT. Application interface; each constructor is one operation.
2. **`src/Common/HttpApi.hs`** — the servant API. Different combinator shapes per endpoint; each is *one valid wire encoding* of the corresponding GADT constructor.
3. **`src/Server/Handlers.hs`** — plain Haskell handlers. Signatures take `User -> args -> Handler result` where `args` matches the GADT constructor's arg shape, not the wire's.
4. **`src/Server/Auth.hs`** — `withAuth` wrapper.
5. **`src/Server/Dispatch.hs`** — the backend dispatcher. **Watch the `updateProfileR` arm**: it unpacks the wire's `UpdateProfilePayload` record into the handler's separate `(Text, Email)` args.
6. **`src/Client/Dispatch.hs`** — the client dispatcher. **Watch the `UpdateProfile` arm**: it packs the GADT's separate `(Text, Email)` args into the wire's `UpdateProfilePayload`.
7. **`app/ClientMain.hs`** — example calls; notice how app code mentions only GADT constructors.

## Running it

In one terminal:

```bash
cabal run server
# Listening on http://localhost:8080
```

In another:

```bash
cabal run client
```

The client exercises every operation and prints results. The streaming endpoint's output should arrive **one line at a time over ~5 seconds** — proving the bytes flow as the server produces them, not after the response is buffered.

## What you'll see

```
═══════════════ GADT → Servant demo ═══════════════

── GetVideo 42 (Just HD) ──
   GADT: GetVideo (VideoId 42) (Just HD)
   Wire: GET /videos/42?quality=HD
Right (VideoInfo {_videoInfo_id = VideoId {unVideoId = 42}, ...})

── UpdateProfile (split args → body record) ──
   GADT: UpdateProfile (UserId 1) "Alice Smith" (Email "alice@new.com")
   Wire: PUT /users/1  body={"_upp_name":"Alice Smith","_upp_email":"alice@new.com"}
Right ()

── SearchUsers ──
   GADT: SearchUsers (Just "al") Nothing 5
   Wire: GET /users/search?q=al&limit=5
Right [User {_user_id = UserId {unUserId = 1}, ...}, ...]

── CreateTodo (1:1) ──
   GADT: CreateTodo (NewTodo "call jenga" "...")
   Wire: POST /todos  body=NewTodo JSON
Right (TodoId {unTodoId = 42})

── StreamLogs (streaming — watch the timing) ──
   GADT: StreamLogs (Just Warn)
   Wire: GET /logs/stream?severity=Warn   newline-framed JSON
   Expected: 10 entries, one every 500ms.
   Each line below printed as it arrives over the wire:

  ← 2026-05-11 ... [Warn] demo log #0
  ← 2026-05-11 ... [Warn] demo log #1
  ← 2026-05-11 ... [Warn] demo log #2
  ...
  (stream closed)

═══════════════ done ═══════════════
```

The lines under "StreamLogs" should appear *with visible delay between each* — that's the streaming flushing per yield.

## The structural punchline

For each operation, the dispatcher does whatever GADT-arg-to-wire-arg transformation makes sense:

```haskell
-- Server side (unpack wire → handler):
updateProfileR = \uid (UpdateProfilePayload name email) ->
  withAuth mAuthHeader $ \user ->
    updateProfileHandler user uid name email

-- Client side (pack handler → wire):
UpdateProfile uid name email ->
  updateProfileR (withToken token) uid
    (UpdateProfilePayload name email)
```

The handler signature stays **domain-shaped** (`UserId → Text → Email → ...`). The wire stays **REST-shaped** (`PUT /users/:id` with a single body record). The dispatcher modules are where these two shapes meet — and they're the ONLY place that has to know about both.

If you decide to move the `name` field to a query param instead, you change ~3 lines (the API field + both dispatcher arms). Application code and handler signatures don't move.
