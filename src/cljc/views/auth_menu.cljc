(ns views.auth-menu
  "The user menu, and the sign up, log in and password reset modals for a signed-out user. ctx's :on
  handles :logout, :signup, (:submit form), (:input form field) and (:show form), where form is
  :register, :login or :forgot. Its :href gives a link's URL from a route."
  (:require
   [jinteki.i18n :refer [tr tr-span]]
   [views.avatar :refer [avatar]]
   [views.utils :refer [valid-email?]]))

(defn- on [ctx & args] (apply (:on ctx) args))

(defn logged-menu [user ctx]
  [:ul
   [:li.dropdown.usermenu
    [:a.dropdown-toggle {:href "" :data-toggle "dropdown"}
     [avatar user {:opts {:size 22}}]
     (:username user)
     [:b.caret]]
    [:div.dropdown-menu.blue-shade.float-right
     (when (:isadmin user)
       [:a.block-link {:href ((:href ctx) "/admin")} "[" [tr-span [:menu_admin "Admin"]] "]"])
     (when (:ismoderator user)
       [:a.block-link "[" [tr-span [:menu_moderator "Moderator"]] "]"])
     (when (:special user)
       [:a.block-link "[" [tr-span [:menu_donor "Donor"]] "]"])
     [:a.block-link {:href ((:href ctx) "/account")} [tr-span [:menu_settings "Settings"]]]
     [:a.block-link (on ctx :logout) [tr-span [:menu_logout "Jack out"]]]]]])

(defn unlogged-menu [ctx]
  [:ul
   [:li
    [:a (merge {:href "" :data-target "#register-form" :data-toggle "modal"} (on ctx :signup))
     (tr [:menu_signup "Sign up"])]]
   [:li
    [:a {:href "" :data-target "#login-form" :data-toggle "modal"} (tr [:menu_login "Login"])]]])

(defn auth-menu [user ctx]
  (if user
    [logged-menu user ctx]
    [unlogged-menu ctx]))

(defn register-error
  "Why the sign up form, with these field values, can't be sent, if it can't."
  [{:keys [email username password confirm-password]}]
  (cond
    (empty? email) "Email can't be empty"
    (empty? username) "Username can't be empty"
    (not (valid-email? email)) "Please enter a valid email address"
    (< 20 (count username)) "Username must be 20 characters or shorter"
    (or (empty? password) (empty? confirm-password)) "Password can't be empty"
    (not= password confirm-password) "Passwords must match"))

(defn post-message
  "The flash message for the response to form's POST, by its status and body, or nil when the page
  should reload."
  [form status body]
  (if (and (= 200 status) (= :forgot form))
    "Reset password sent"
    (case status
      401 "Invalid login or password"
      403 (or (:error body) "Account banned")
      421 "No account with that email address exists"
      422 "Username taken"
      423 "Username too long"
      424 "Email already used"
      nil)))

(defn check-message
  "The flash message for the response to the check of a sign up field, :username or :email."
  [field status]
  (case [field status]
    [:username 422] "Username taken"
    [:username 423] "Username too short/too long"
    [:email 422] "Email taken"
    ""))

(defn- input [ctx form field attrs]
  [:p [:input (merge {:type "text" :name (name field)} attrs (on ctx :input form field))]])

(defn register-form [ctx flash-message]
  [:div#register-form.modal.fade
   [:div.modal-dialog
    [:h3 "Create an account"]
    [:p.flash-message flash-message]
    [:form (on ctx :submit :register)
     [input ctx :register :email {:placeholder "Email"}]
     [input ctx :register :username {:placeholder "Username" :maxLength "16"}]
     [input ctx :register :password {:type "password" :placeholder "Password"}]
     [input ctx :register :confirm-password {:type "password" :placeholder "Confirm password"}]
     [:p [:button "Sign up"]
      [:button {:data-dismiss "modal"} "Cancel"]]]
    [:p "Already have an account? " \
     [:span.fake-link (merge (on ctx :show :login) {:data-dismiss "modal"}) "Log in"]]
    [:p "Need to reset your password? "
     [:span.fake-link (merge (on ctx :show :forgot) {:data-dismiss "modal"}) "Reset"]]]])

(defn forgot-form [ctx flash-message]
  [:div#forgot-form.modal.fade
   [:div.modal-dialog
    [:h3 "Reset your Password"]
    [:p.flash-message flash-message]
    [:form (on ctx :submit :forgot)
     [input ctx :forgot :email {:placeholder "Email"}]
     [:p [:button "Submit"]
      [:button {:data-dismiss "modal"} "Cancel"]]
     [:p "No account? "
      [:span.fake-link (merge (on ctx :show :register) {:data-dismiss "modal"}) "Sign up!"]]]]])

(defn login-form [ctx flash-message]
  [:div#login-form.modal.fade
   [:div.modal-dialog
    [:h3 "Log in"]
    [:p.flash-message flash-message]
    [:form (on ctx :submit :login)
     [input ctx :login :username {:placeholder "Username"}]
     [input ctx :login :password {:type "password" :placeholder "Password"}]
     [:p [:button "Log in"]
      [:button {:data-dismiss "modal"} "Cancel"]]
     [:p "No account? "
      [:span.fake-link (merge (on ctx :show :register) {:data-dismiss "modal"}) "Sign up!"]]
     [:p "Forgot your password? "
      [:span.fake-link (merge (on ctx :show :forgot) {:data-dismiss "modal"}) "Reset"]]]]])
