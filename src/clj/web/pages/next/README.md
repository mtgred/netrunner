# /next pages

Pages rendered on the server from the shared views in `src/cljc/views`, and kept live by Datastar.

- `routes.clj`: the pages and their handlers. In dev a change shows without a restart.
- `layout.clj`: the page shell, `html`, and the responses: `fragment`, `sse-once`, `page-with-toast`.
- `ds.clj`: what a page sends and how a handler reads it: `post`, `js`, `edn`, `data`, `signals`.
- `resources/public/lib/js/mpa.js`: browser behaviour, as `nr`.

## Add a page

1. Write `(defn content [request] ...)` that returns hiccup. Reagent-style hiccup from the shared views works.
2. Add it to `pages` in `routes.clj`: `"/thing" #'thing/content`.

## Add a control to the board

A shared view asks for an element's handlers with `(on ctx :element args)`. Answer in `on-fn` in `game.clj`:

```clojure
:gameplay-option (let [[k] args]
                   {:data-on:change (post-action "set-property" {:key k :value (ds/js-edn "el.checked")})})
```

`post-action` sends a game command. Its data is Clojure data, and the page shows it as it is:

```html
data-on:change="@send('/next/game/action', `{:command 'set-property', :args {:key :trash-like-cards, :value ${el.checked}}}`)"
```

A value that the browser fills in is `(ds/js "el.value")` for a string, and `(ds/js-edn "el.checked")` for a boolean, a number or EDN text.
Data that several handlers of an element send goes on the element once: `{:data-card (ds/edn card)}`.
An element with no answer logs a warning, and fails `game_test` if a scene there shows it.

For a request of your own: `(ds/post "/next/thing/save" {:id id})` in the attribute, a POST route with `wrap-anti-forgery`, and `(ds/data request)` in the handler.

## Add state that one viewer has

Open popups, tabs and the like are page state: the server keeps it for each user and game.

1. Send it: `(post-page {:stats-tab tab})`.
2. Add the key to the `select-keys` in `page-handler`.
3. Read it where the board's ctx is made: `(:stats-tab page :stats)`.

## Add a signal

A signal is state that the browser keeps.

- For the browser only, like the highlighted completion: `{:data-signals:_chat-hi "-1"}` is `$_chatHi`. The `_` keeps it out of requests.
- For the server to read on each request, like the card browser's filters: `{:data-bind "searchQuery"}`, and `(ds/signals request)` in the handler.
- To get the page again when one changes, see `list-attrs` in `cards.clj`.

## Add browser behaviour

An attribute holds what needs Datastar: `$signals` and `@actions`, with a line of glue at most.
DOM work and state kept between events go in `mpa.js`, as a Datastar action: `{:data-init "@toastShow()"}`.
An action gets the element and the event, and can send a request: `{:data-on:click "@cardClick()"}` sends the element's `data-card`.
Keep a request with data from Clojure as `ds/post`, so that the data stays next to the handler that reads it. It renders as the `@send` action.
In dev, a page load gets the changed file.

## Check a change

`lein eftest web.pages.next.game-test web.pages.next.ds-test` renders every seat of a few games, and checks what `ds/post` sends.
