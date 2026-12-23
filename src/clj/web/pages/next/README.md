# /next: the site as server pages

The same views as the SPA, rendered on the server. The browser gets HTML, and [Datastar](https://data-star.dev) keeps it up to date. There is no client state to sync and no cljs build for these pages.

## How it works

1. A page is hiccup. `content` in the page's namespace returns it, and `routes.clj` serves it at `/next/<page>`.
2. An element says what the browser does in `data-*` attributes, as JS that Datastar runs. `(ds/post path data)` is the JS that sends Clojure data to a handler.
3. The handler reads the data with `(ds/data request)`, changes things, and answers with `(ds/respond request effects)`: most of the time the page's hiccup again.
4. Datastar morphs the answer into the page: each top element replaces the one with the same `id`, and only what differs changes in the DOM. Focus and scroll stay, and so does typed text while the answer renders the input's `value` as before.
5. A page that changes by itself opens a stream, and the server sends to it when something happens.

State lives on the server: in the database, in the game, or in an atom by username for what one viewer has open. The browser keeps what is its own, like the text in an input, as Datastar signals.

| File | What it has |
|---|---|
| `routes.clj` | The pages and the routes of their handlers. |
| `ds.clj` | Datastar's SDK and wire, behind helpers for what a page writes and what a handler reads and answers. Read its ns docstring first. |
| `layout.clj` | The page shell: head, navbar, sign-in forms, toasts, modal. |
| `html.clj` | Hiccup to HTML, for the Reagent-style hiccup of the shared views. |
| `<page>.clj` | A page: its `content`, its `ctx` for the shared view, its handlers. |
| `status.clj`, `auth.clj`, `replay.clj` | Not pages: the top bar and its stream, the sign-in handlers, replay sessions. |
| `resources/public/lib/js/mpa.js` | Browser behaviour, as Datastar actions. |
| `src/cljc/views/` | The views, shared with the SPA. |

## A page from start to end

The users page lists moderators with a Remove button each. The code below is from `users.clj`, shortened.

The view is shared with the SPA, so it only names its elements. `on` asks the frontend for an element's handlers:

```clojure
;; src/cljc/views/users.cljc
[:button.delete (on ctx :remove-user k (:username d)) "Remove"]
```

The page answers in the `:on` of its `ctx`, with attributes. `act` is the JS that sends an action to the page's handler:

```clojure
(defn- act
  ([k] (act k nil))
  ([k data] (ds/post "/next/users/act" (merge {:action k} data))))

(def ^:private ctx
  {:on (fn [element & [k username]]
         (case element
           :remove-user {:data-on:click (act :remove-user {:user-type k :username username})}
           ...
           (ds/unhandled :users element)))})
```

The browser's inspector shows this, with the data as it is. In the page's source and in a test each `'` is `&apos;`:

```html
<button class="delete" data-on:click="@send('/next/users/act', `{:action :remove-user, :user-type :mods, :username 'alice'}`)">
```

The page is the view inside one element with an `id`, so that an answer can replace it:

```clojure
(defn- page [db user]
  (let [users (:success (admin/fetch-users db user))]
    [:div#users-page {:style {:display "contents"}}
     (users-page ctx {:user user
                      :mods (filter :ismoderator users)
                      ...})]))

(defn content [{db :system/db user :user}]
  (page db user))
```

The handler does the action, then answers with the page as it is now and a toast. It has no check of its own: each `web.admin` fn that it calls checks the user and returns an `:error` for one who may not do it. A handler that does more than call one of them checks the user itself.

```clojure
(defn act-handler [{db :system/db user :user :as request}]
  (let [{:keys [action user-type username]} (ds/data request)
        {:keys [error]} (case action
                          :remove-user (admin/edit-user! db user {:action :admin/remove-user :user-type user-type :username username})
                          ...)
        toast (cond
                error ["error" error]
                (= action :remove-user) ["success" (str "Removed " username)])]
    (ds/respond request {:patch (page db user) :toast toast})))
```

Two lines in `routes.clj` serve it: the page in `pages`, and the handler with the other routes that a signed-in user sends to.

```clojure
"/users" #'users/content
["/next/users/act" {:post #'users/act-handler}]
```

## Recipes

### Add a page

1. Write `content`, a fn of the request that returns hiccup, and add it to `pages` in `routes.clj`. A page with no view in the SPA is plain hiccup with its attributes in place, and needs no `ctx`.
2. A page is served to everyone. Show a signed-out or unauthorized user something else, as the `users-page` view does, or open the sign-in form with `[:div {:data-init "@login()"}]`, as `lobby.clj` does. Check again in the handler: the routes of a signed-in user's requests only check that there is a user. Only `/next/admin/act` checks for an admin.
3. The navbar's links are in `src/cljc/views/navbar.cljc`, shared with the SPA.

### Handle an element

Add a case to the page's `:on`. It returns a map of attributes, or nil for an element that does nothing here. An element with no case gets the default, `ds/unhandled`: a warning in the log, once, and a failed test, if one renders the element under the `unhandled-throws` fixture.

On the board the `:on` is `on-fn` in `game.clj`, and a game command is `(post-action "credit")`. What the page renders only decides what is offered: the server checks each command again, as it does for the SPA.

A new element of a shared view needs an answer in the SPA too, while it exists, in the `:on` of `src/cljs/nr/<page>.cljs`. Most of those have no default, so a missing case throws when the SPA renders the element. The view's ns docstring lists the elements it asks for: add yours.

### Send data

`(ds/post path data)` sends Clojure data, and `(ds/data request)` gives it back. It travels as EDN text in the request's body, so it must be data that EDN can read back.

A value that only the browser has is a JS expression: `(ds/js "el.value")`, `(ds/js "el.checked")`, `(ds/js "$_draft")`. The handler gets its string, number or boolean. The expression can't hold `{`, `}` or a backtick.

```clojure
:filter {:data-on:change (act :filter {:key arg :value (ds/js "el.value")})}   ; deckbuilder.clj
```

For a text input, `ds/typed` sends the text when the user stops typing: see `deckbuilder.clj`. `ds/submit-text` with `ds/disabled-while-blank` make a form that sends a text and clears it: see `users.clj`.

A POST needs the CSRF token. `ds/post` sends it, and the routes check it.

### Answer

`(ds/respond request & effects)`. An effect is a map, and it can have:

| Key | What the browser does |
|---|---|
| `:patch` | Morphs the hiccup into the page, by the `id` of its top elements. With `:selector` and `:mode` (`:inner`, `:append`, `:replace`, ...) it goes to that element. |
| `:remove` | Removes the elements of a selector. |
| `:signals` | Sets signals: `{:_draft ""}`. |
| `:toast` | Shows a toast: `["success" "Saved"]`, or `["error" hiccup {:time-out 0}]`. One that says the same as the last one is dropped, while any toast still shows. |
| `:script` | Runs JS. |
| `:redirect` | Goes to a path. |
| `:cookies` | Sets cookies, as ring's `:cookies`. |

The parts of one effect are done in the order of the table. `:selector` and `:mode` are for that effect's `:patch`, so patches to two places are two effects.

A handler that changes nothing on the page answers `{:status 204}`. That is what most handlers of the board, the lobby and the chat do: what they change reaches the page through its stream. A card zoom comes as an answer there, and so does the redirect when the viewer leaves a game.

### Keep state for one viewer

What a viewer has open (a tab, a popup, a deck being edited) is page state: an atom in the page's namespace, by username. The handler changes it and answers with the page: see `pages` in `users.clj`. On a page that others change (the board, the lobby, the chat) the handler answers 204 and the stream sends what changed, to every tab of the viewer: see `act-handler` and `push!` in `chat.clj`, and `page-states`, `post-page` and `page-handler` in `game.clj` for the board.

Page state is in memory: all the tabs of a user share it, and a server restart clears it.

### Keep state in the browser

A signal is a value that the browser keeps, `$name` in an attribute's JS. Use one for what the server has no use for until it's sent: the text in an input, which item is highlighted.

```clojure
[:div {:data-signals:_open "false"}
 [:button {:data-on:click "$_open = !$_open"} "Details"]
 [:div {:data-show "$_open"} ...]]
```

- Start a signal's name with `_`. Every other signal goes with every `ds/post`, and `(ds/signals request)` reads them: only the card browser does this, for its filters.
- One signal has three spellings: `:data-signals:_chat-hi "-1"` declares it, `$_chatHi` is its value in JS, and `"_chatHi"` is its name, which `(ds/signal :chat :hi)` gives.
- `{:data-bind "_draft"}` ties an input to a signal, both ways, and declares it if it's missing.
- `data-signals` sets its signal each time its element enters the page. A signal that must outlive a replaced element is declared on one that stays.
- What only changes what this tab shows is a signal, with `data-show`. What changes what the server gets from the database is page state, sent with `ds/typed`.
- Write `$x - 1` with the spaces: a `-` right after a signal's name is read as part of the name.

### Push from the server

A page that changes when others do something has a stream. Three parts, here from `chat.clj`, shortened:

```clojure
(defonce ^:private streams (atom {}))            ; username -> sse -> info

(ds/connect "/next/chat/stream")                 ; in the page: opens the stream, and again when it drops

(defn stream-handler [request]                   ; a GET route
  (ds/stream request streams {:request (select-keys request [:user :system/db :system/chat])}  ; kept with the stream
             {:on-open (fn [sse] (send-page! sse request))}))
```

Then send to the streams when something happens:

```clojure
(doseq [[username sses] @streams
        [sse {:keys [request]}] sses]
  (locking sse
    (in-language (:user request)
      (ds/send! sse {:patch (page request)}))))
```

- Send the whole page, not the piece that changed: the morph finds the difference, and a stream that missed a push is right again at the next one. Appending a line needs a count of what each stream has, and a way to recover.

- `ds/send!` takes the same effects as `ds/respond`, but for `:cookies`.
- Lock the `sse`: pushes come from many threads.
- A push runs outside the request, so `tr` needs `in-language`.
- The page learns that something happened through a hook of the namespace that owns the event: `chat/on-event`, `lobby/on-broadcast`, `ws/on-send`.
- A stream closes while its tab is hidden, and opens again when it shows. So what a user can see is up to date, a hidden tab holds no connection, and nothing reaches a hidden tab: no sound, no toast. Send the whole page in `:on-open`.
- A stream keeps no record of what it sent. For an event that the state holds, like a game's toasts and sounds, render an element with the event's id and a `data-init`: it runs once, when the element comes into the page, and a tab that was hidden gets it when it shows again. See `game-toasts` and `game-sounds` in `game.clj`.
- A page load closes the stream and the next page opens a new one. A closed stream does not mean that the user left. The board page says that it is there with a request every 30 seconds: see `heartbeat-handler` in `game.clj`.
- Every page of a signed-in user already has the status stream, from the layout: it keeps the top bar up to date, a second late at most for the game count, and shows the toasts and plays the lobby sounds of site events (`status.clj`). A page's own stream sends only what is in `#main`.
- Don't add a stream for what a handler's answer can do: see the connection limit below.

### The 6 connection limit

Over HTTP/1.1 a browser opens at most 6 connections to a site, shared by all of its tabs. An open stream holds one for as long as it is open. When all 6 are held, every other request to the site waits, with no error: clicks do nothing and pages don't load.

- A visible tab holds 1 connection for the status stream, and 1 more on a page with its own stream: the board, the lobby, the chat. A hidden tab holds none.
- So the limit is reached with 3 visible windows on such pages, or 6 on other pages, in one browser. Tabs in the background don't count.
- HTTP/2 and HTTP/3 have no such limit: all requests share one connection. The server itself speaks only HTTP/1.1, so they come from the TLS proxy in front of it. Production must have one that serves HTTP/2: Caddy and Cloudflare do by default, nginx needs `http2 on;`.
- To check a deployment, open the browser's devtools, Network tab, and enable the Protocol column: the page and its `/next/.../stream` requests must say `h2` or `h3`.
- The dev stack and a server port opened without a proxy are HTTP/1.1, so the limit applies there.

### Add browser behaviour

An attribute holds `$signals` and `@actions`, with a line of glue at most. DOM work, and state between events, is an action in `mpa.js`. The replay's keys in `game.clj` have the most glue left: a table of key to request, with no DOM work.

```js
// mpa.js, in actions. ctx has the element el and the event evt.
blockMenuClose({ el }) {
  el.closest('.block-menu').style.display = 'none';
},
```

```clojure
:menu-cancel {:data-on:click "@blockMenuClose()"}
```

- An action reads and sets signals as `$.name`.
- A request with data from Clojure stays in Clojure, next to the handler that reads it. An action that sends one gets it as a function to call: see `ds/callbacks`. A callback whose JS is nil is left out, so the action calls it as `to.name?.()`: that is how a viewer who may not do something sends nothing. The requests that `mpa.js` writes itself are those whose data the browser has: a card's click, drop and zoom, the pane's size, a replay file.
- A key on the board is a callback in `key-handlers` in `game.clj`, called in `boardKeys` in `mpa.js`. `space-command` is the model.
- A morph sets an element's attributes back to what the server rendered. What an action sets on an element (a style, a class) lasts until then, unless the element names the attribute in `data-preserve-attr`, or has `data-ignore-morph`.
- Data that several handlers of an element need goes on the element once, `{:data-card (ds/edn card)}`, and the action reads `el.dataset.card`.
- Useful attributes: `data-on:click`, `data-on:keydown__window` (on the window), `data-on:input__debounce.300ms`, `data-on:submit__prevent`, `data-init` (runs when the element enters the page, and again when a morph changes its value), `data-show`, `data-class:name`, `data-attr:name`, `data-text`, `data-ignore-morph` (a morph leaves this element as it is, and the server changes it only by its own `:selector`). The rest is in Datastar's reference.
- `(ds/follow "_pinned")` are the attributes of a list that stays at its end as lines come, like a chat.

### Test

A page is a function of data, so a test renders it and looks at the HTML:

```clojure
;; one-at-a-time: with-redefs works on every thread, so these tests wait for each other
;; unhandled-throws: an element with no handlers fails the test
(use-fixtures :each one-at-a-time unhandled-throws)

(defn- users-page [user]
  (with-redefs [web.admin/fetch-users (fn [_ _] {:success [{:_id "1" :username "amod" :ismoderator true}
                                                          {:_id "2" :username "anto" :tournament-organizer true}]})
                web.admin/fetch-ip-bans (fn [_ _] {:success [{:username "bad" :ip-address "1.2.3.4"}]})]
    (html/html (#'next-users/page nil user))))

(deftest staff-see-the-users-page
  (let [page (users-page {:username "m" :ismoderator true})]
    (is (re-find #"amod" page))
    ...)
  (is (not (re-find #"Moderators" (users-page {:username "u"})))))
```

A handler's test calls it with `answer`, which gives the effects it answers with:

```clojure
(some :toast (answer next-users/act-handler {:user user}
                     {:action :remove-user :user-type :mods :username "amod"}))
;; => ["error" "Not allowed"] for a user who is not staff
```

Both are in `admin_test.clj`. In the HTML that a test sees each `'` of an attribute is `&apos;`. `mpa.js` has no tests: check it in a browser.

`game_test.clj` renders the board for each seat over a set of game states. `ds_test.clj` covers the wire.

```
lein eftest web.pages.next.ds-test web.pages.next.game-test
```

### Work on it

- Start the site as usual and open `http://localhost:1042/next`. Evaluate a changed file in the REPL and act again or reload: no build, no restart. A changed `mpa.js` needs a page reload.
- The page's source shows each element's request, or the `mpa.js` action that sends it. The Network tab shows an answer as `datastar-patch-elements` and `datastar-patch-signals` events. A 204 has none: what it changed is on the page's stream request.
- A `403` is a POST whose CSRF token is missing or old: reload the page after a server restart. A `401` is a request of a signed-out user, or of a non-admin to `/next/admin/act`.

## Rules of thumb

- Give what you patch an `id`: Datastar finds the element to morph by it. A patch whose `id` is not in the page is dropped, with a warning in the browser's console.
- Render the whole page again in an answer. Morphing makes it cheap in the browser, and there is one way to render.
- Hiccup strings are escaped. Raw HTML needs `hiccup2.core/raw`.
- `TODO(spa removal)` marks what goes away with the SPA.
