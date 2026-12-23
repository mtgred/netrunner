# /new: the site as server pages

The same pages as the SPA, rendered to HTML on the server. A click sends Clojure data to a handler, the handler answers with the page as it is now, and [Datastar](https://data-star.dev), a small JS library, changes what differs in the browser. The browser has no copy of the server's state, so there is nothing to keep in sync.

`/new` is always these pages, and `/old` always the SPA. The root is the SPA for now.

As long as the SPA is there, it is the reference: a page here looks and works the same, except where the nicer thing is also the easier one to build.

Files named without a folder are in this one.

## A click from start to end

The Remove button of the users page, `/new/users`, which only staff can use:

```clojure
;; src/cljc/views/users.cljc: the view names the element, :remove-user. The SPA renders it too
[:button.delete (on ctx :remove-user k (:username d)) "Remove"]

;; users.clj, shortened: ctx gives the attributes of each element, from its name and other args
(ns web.pages.new.users
  (:require [web.pages.new.ds :as ds :refer [act]]))

(def ^:private ctx
  {:on (fn [element & [k username]]
         (case element
           :remove-user {:data-on:click (act :remove-user {:user-type k :username username})}
           (ds/unhandled :users element)))})

;; The handler does it, and answers with the page and an effect, here a toast. ds/respond has them all
(defn act-handler [{db :system/db user :user :as request}]
  (let [{:keys [action user-type username]} (ds/data request)
        effect (case action
                 :remove-user (if (:error (admin/edit-user! db user ...))
                                {:toast ["error" "Not allowed"]}
                                {:toast ["success" (str "Removed " username)]})
                 nil)]
    (ds/respond request {:page (page request)} effect)))

;; routes.clj: GET /new/users shows page, POST /new/users runs act-handler
(page-route "/users" #'users/page #'users/act-handler)
```

`act` gives the JS that POSTs the action and its data to the page's own URL. The browser's inspector shows it as you wrote it, but with single quotes, which `ds/data` reads back:

```html
<button class="delete" data-on:click="@act(`{:action :remove-user, :user-type :mods, :username 'alice'}`)">
```

`page` is a fn of the request that returns hiccup. The first load and each answer send all of it, and Datastar *morphs* it into the page that is there: it changes only what differs, so focus, scroll and typed text stay.

## Form pages and live pages

A form page changes when its user clicks. A live page also shows what others do: each visible tab holds a stream open, and the server sends the page on it.

| | Form page | Live page |
|---|---|---|
| Pages | account, admin, cards, deck builder, prizes, stats, tournament, users | the board, the lobby, the chat |
| A handler ends with | `(ds/respond request {:page (page request)} effect)` | `{:status 204}`, an empty answer |
| Other tabs show the change | after their next click | at once |

`(ds/push! :chat)` sends the chat page to all who have it open: `:chat` is the name that its `stream-handler` gives to `ds/stream`. The call is where the change is made, in code that the SPA uses too: see `web.chat`, `web.lobby` and `web.game`. A handler pushes only what is for its own user: `(ds/push! :chat [username])` after they pick a channel, or an effect in place of the page, as a fn of the request: `(ds/push! :chat [username] (constantly {:toast ["error" "No"]}))`.

## If you know the SPA

| In the SPA | Here |
|---|---|
| `src/cljs/nr/users.cljs` | `users.clj`, with the same `src/cljc/views/users.cljc` |
| `{:on-click #(ws/ws-send! [:admin/ip-unban-user {:username k}])}` | `{:data-on:click (act :ip-unban {:username k})}` |
| `(defmethod ws/event-msg-handler :admin/ip-unban-user ...)`, which takes the user out of an atom | nothing: the answer is the page without them |
| `(ws/ws-send! [:game/watch {:gameid id}])` | the handler calls `@(ws/run-event! request :game/watch {:gameid id})`: it runs the same websocket handler, and returns its reply, if any |
| `r/atom` for what is selected, an open dialog, a deck being edited | `(ds/page-state request :users {})`: an atom on the server, which belongs to the open page, starts as `{}` and is gone after a reload |
| `r/atom` for the text of an input | a signal, `$_draft`: a value that Datastar keeps in the browser |
| `(non-game-toast "Saved" "success" nil)`, `(navigate "/play")` | an effect: `{:toast ["success" "Saved"]}`, `{:redirect "/new/play"}` |
| JS interop | an action in `resources/public/lib/js/mpa.js`, called as `@name()` |

## Add a button

One that unblocks everybody, on the account page:

```clojure
;; src/cljc/views/account.cljc, under the list of blocked users. The ns docstring lists the elements: add it
(when (seq (:blocked-users s))
  [:button (merge {:type "button"} (on ctx :unblock-all)) [tr-span [:settings_unblock-all "Unblock all"]]])

;; account.clj, in ctx
:unblock-all {:data-on:click (act :unblock-all)}

;; account.clj, in act-handler. page! changes the page state, here the settings as edited, :s, which
;; Update Profile saves. A branch ends with an effect, or nil
:unblock-all (do (page! assoc-in [:s :blocked-users] [])
                 {:toast ["info" (tr [:settings_unblocked-all "Unblocked all"])]})

;; src/cljs/nr/account.cljs, in ctx, as long as there is an SPA
:unblock-all {:on-click #(swap! s assoc :blocked-users [])}
```

- Don't forget the last one: most SPA pages throw when they render an element that they have no case for. On /new that element does nothing, and the server's log says so, once. The case of an element that needs nothing here is `nil`.
- The texts go in `resources/public/i18n/en/ui.ftl`: `settings_unblock-all = Unblock all`.
- A button in a form submits it too, unless it has `:type "button"`.
- Anyone can send a request by hand, with any data. The route checks only that they are signed in, see `visitor-actions` in `routes.clj` for what needs no account. So the handler checks what they may do, and calls `str` on what must be text.
- For a value that only the browser knows, write JS: `(act :set {:k k :value (ds/js "el.value")})`. `el` is the element, and `evt` the event.
- After a handler changes the user, `(:user request)` is still the old one: pass the new one to `page`. The user's open streams have the old one too: `ds/set-option!` changes an option there.

## Add a key to the board

This makes "i" do what the "Indicate paid ability" button does. In `key-handlers` in `board.clj`, next to Space:

```clojure
(when (player? gs)
  {" " (space-command gs)
   "i" (send-command "indicate-action")})
```

A key whose value is nil does nothing, and in a text field only Escape works. The commands are in `src/clj/game/core/process_actions.clj`. Give a key the same condition as its button in `src/cljc/views/gameboard/`, mostly in `button_pane.cljc`: the engine also takes commands that the page has no button for at that time, like a draw in phase 1.2.

The board's elements don't use `act`. `send-command` sends a game command, `say` a chat message, and `post-page` changes the page state: see `on-fn` in `board.clj`. Commands go one at a time: until the server has done the last one, another click does nothing.

## Add a page

1. Write `page`, a fn of the request that returns hiccup. `prizes.clj` is a short one to copy from.
2. Add `(page-route "/games" #'games/page)` to `routes.clj`, with an `act-handler` if it has buttons.
3. Anyone can open a page, so `page` must also work when nobody is signed in and `(:user request)` is nil: show less, or open the sign-in form with `[:div {:data-init "@login()"}]`.
4. Link to it in `src/cljc/views/navbar.cljc`. The SPA has the same navbar, so a link to a page that is only on /new goes in `#?(:clj ...)`.

This is a whole live page, the started games:

```clojure
(ns web.pages.new.games
  (:require
   [web.lobby :as lobby]
   [web.pages.new.ds :as ds]))

(defn page [{user :user}]
  [:div.container
   [:ul (for [{:keys [gameid title started]} (lobby/visible-lobbies user)
              :when started]
          [:li {:id gameid} title])]
   (when user
     (ds/connect "/new/games/stream"))])    ; a stream needs a user

(defn stream-handler [request]
  (ds/stream request :games (fn [request] {:page (page request)})))
```

```clojure
["/games/stream" {:get #'games/stream-handler}]    ; routes.clj, with the other streams
(ds/push! :games)                                  ; web/lobby.clj, next to (ds/push! :lobby)
```

- A tab closes its stream when it's hidden. When it shows again it opens a new one, which starts with the page as it is then. So a hidden tab gets no sounds or toasts, and a closed stream doesn't mean that the user left: while they have a game, each page tells the server that they are there with a request every 30 seconds, see `heartbeat-handler` in `game.clj`.
- To do something once, like playing a sound, send an element with a new `id` and a `data-init`: its JS runs when the element comes into the page. It also runs when the page loads with it, unless it starts with `@isNew() && `. See `game-sounds` in `board.clj`.
- To show a user a toast on any page, also of the SPA: `(ws/chsk-send! username [:lobby/toast {:type "info" :message "Hi"}])`. What the websocket sends a user goes to `on-event!` in `status.clj` too. That pushes it to the status stream, which every page of a signed-in user has for the top bar.

## State in the browser

What is open or typed belongs to one load of the page, as in the SPA: another tab has its own, and a reload closes it.

- What the browser can show by itself is a signal, like an open menu, or a text that isn't sent yet.
- What the server needs to draw the page is in an atom, `(ds/page-state request :users {})`. The signal `$pageId`, which goes with every request, says which page's. On the first load there is none yet, and `page` sees `{}`.
- What must outlive the page is in the database, or in a cookie, like the chat's channel in `chat.clj`. What the SPA can change too is in the server code that both use, like `web.chat`.

```clojure
[:div {:data-signals {:_open false}}                     ; its first value
 [:button {:data-on:click "$_open = !$_open"} "Details"]
 [:p {:data-show "$_open" :style {:display "none"}}      ; hidden until Datastar has loaded
  "..."]]

;; Sends the text, and empties the input
[:form {:data-on:submit__prevent (ds/submit-text "_draft" (fn [text] (act :say {:msg text})))}
 [:input {:data-bind "_draft"}]                          ; $_draft is its text
 [:button (ds/disabled-while-blank "_draft") "Send"]]

;; Filters a list as the user types. The handler keeps the text in the page state, as :query
[:input (ds/typed "_query" (fn [text] (act :query {:text text})))]
[:button {:data-on:click (str "$_query = ''; " (act :query {:text ""}))} "Clear"]
```

- The page has one `$_open`, not one per element as with a local `r/atom`. So a list keeps the id of its open row in one signal, see `$_menu` in `chat.clj`.
- Start a signal's name with `_`, or it goes to the server with every request. Besides `$pageId`, `$username` and `$replay`, which every page has, only the card browser wants that, for its filters.
- A `-` is part of a signal's name: `$_x-1` is a signal, and `$_x - 1` a subtraction.
- `ds/typed` sends the text 300 ms after the last key, and the user may click or press Enter before that. So an action that needs the text sends it too: `(act :add {:text (ds/js "$_query")})`.

Keep the JS in an attribute to one line. For more, write an action in `mpa.js`: `@countdown(end)` in an attribute calls `countdown({ el, evt }, end)` there, with the element and the event.

A morph sets text and attributes back to what the server rendered. These stay: signals, what `data-show` and the like do with them, and what the user typed, ticked or picked, until the server renders another value for that field. A handler changes a signal by sending it: `{:signals {:_draft ""}}`. To keep an attribute that an action changed, name it in `data-preserve-attr`. To keep all of an element, also its text, give it `data-ignore-morph`: only a `:patch` with its `:selector` then changes it.

If a user can type, tick or pick something in the rows of a list, give each row an `id`, or it can end up in another row. `:key` does nothing here. A button that does something else after a click loses the focus, so that Space doesn't press what came in place of the clicked one. A toggle needs an `id` to keep it, see `:show-decklists` in `board.clj`.

## Test

```clojure
(ns web.pages.new.prizes-test ...)

;; one-at-a-time: with-redefs works on every thread, so these tests wait for each other
;; unhandled-throws: an element with no case fails the test
(use-fixtures :each one-at-a-time unhandled-throws)

(html/html (prizes/page {:user {:username "m" :ismoderator true}})) ; the page's HTML, in which ' is &apos;
(answer prizes/act-handler {:user {:username "u"}} {:action :load :username "x"})
;; => [{:page [...]} {:toast ["error" "Not allowed"]}]
```

The helpers are in `test/clj/web/pages/new/test_helpers.clj`, and `admin_test.clj` next to it is a short example. Without a page id each request starts with a new page state: for a test of two clicks, make the request with `(on-page {:user ...})`. A live page's handler answers only 204, so test what its stream sends, by `with-sent`, as `chat_test.clj` does. Run a test with `bin/test-focus web.pages.new.admin-test`, or in the REPL, where `with-redefs` changes the running site too while the test runs. `mpa.js` has no tests: check it in a browser.

## When it doesn't work

The pages are at `http://localhost:1042/new`. After a change to a Clojure file evaluate it, and click again. That is enough for `routes.clj` too. After a change to `mpa.js`, or to a style in `src/css`, which the dev stack compiles, reload the page. After a change to a text in `ui.ftl` evaluate `(jinteki.i18n/load-dictionary! "public/i18n")`.

| You see | Why |
|---|---|
| The request is sent, and nothing changes | A 204 on a form page, no push on a live page, or an exception: see the server's log |
| An empty users, prizes, admin or tournament page | You aren't staff, or a tournament organizer. The first user to register on a new database is an admin, and can add organizers on the users page |
| The page reloads at a click | A 401 on the admin page: the request needs an admin. Or a 403: an old CSRF token, after a server restart, or a login or logout in another tab |
| A click opens the login form | A 401: nobody is signed in, and the request needs a user |
| 404 | `act` on a page with no `act-handler`, like the board |
| Every request waits, with no error | The connection limit |

## The 6 connection limit

Over HTTP/1.1 a browser opens at most 6 connections to a site, for all of its tabs, and an open stream holds one. When all 6 are held every other request waits: clicks do nothing and pages don't load.

- A visible tab holds 1 for the status stream, and 1 more on a live page. A hidden tab holds none. So 3 windows on live pages reach the limit.
- HTTP/2 and HTTP/3 don't have it. The server speaks only HTTP/1.1, so production needs a proxy that serves HTTP/2: Caddy and Cloudflare do by default, nginx needs `http2 on;`, and `proxy_buffering off;` for the streams. The Network tab's Protocol column must say `h2` or `h3`. The dev stack has the limit.

## More

- `ds.clj`: the fns that pages and handlers call. Their docstrings are the reference.
- `layout.clj`: the document around a page, with the navbar and the sign-in forms, and `modal`, for a popup. `status.clj`: the top bar.
- `board.clj`: what the board shows. `game.clj`: its stream and requests. `replay.clj`: replays.
- `html.clj`: renders the Reagent-style hiccup of the shared views. Strings are escaped.
- [The Tao of Datastar](https://data-star.dev/guide/the_tao_of_datastar), 5 minutes, and its [attributes](https://data-star.dev/reference/attributes).
- MPA, as in `mpa.js`, is "multi-page app": these pages. `TODO(spa removal)` marks what can be simpler without the SPA.
