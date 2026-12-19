(ns views.auth-menu
  (:require
   [jinteki.i18n :refer [tr tr-span]]
   [views.avatar :refer [avatar]]))

(defn logged-menu [user on-logout]
  [:ul
   [:li.dropdown.usermenu
    [:a.dropdown-toggle {:href "" :data-toggle "dropdown"}
     [avatar user {:opts {:size 22}}]
     (:username user)
     [:b.caret]]
    [:div.dropdown-menu.blue-shade.float-right
     (when (:isadmin user)
       [:a.block-link {:href "/admin"} "[" [tr-span [:menu_admin "Admin"]] "]"])
     (when (:ismoderator user)
       [:a.block-link "[" [tr-span [:menu_moderator "Moderator"]] "]"])
     (when (:special user)
       [:a.block-link "[" [tr-span [:menu_donor "Donor"]] "]"])
     [:a.block-link {:href "/account"} [tr-span [:menu_settings "Settings"]]]
     [:a.block-link {:on-click on-logout} [tr-span [:menu_logout "Jack out"]]]]]])

(defn unlogged-menu [on-signup]
  [:ul
   [:li
    [:a {:href "" :data-target "#register-form" :data-toggle "modal"
         :on-click on-signup} (tr [:menu_signup "Sign up"])]]
   [:li
    [:a {:href "" :data-target "#login-form" :data-toggle "modal"} (tr [:menu_login "Login"])]]])

(defn auth-menu [user {:keys [on-logout on-signup]}]
  (if user
    [logged-menu user on-logout]
    [unlogged-menu on-signup]))
