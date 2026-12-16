(ns web.pages.next.auth
  "Sign up, log in, password reset and sign out. The forms post as the SPA's do, to the same
  handlers, and the page shows their flash message or reloads."
  (:require
   [views.auth-menu :refer [check-message post-message register-error]]
   [views.utils :refer [valid-email?]]
   [web.auth :as auth]
   [web.pages.next.ds :as ds]
   [web.pages.next.layout :as layout]))

(defn- flash [form message]
  (layout/fragment [:p.flash-message message] {:selector (str "#" (name form) "-form .flash-message")}))

(defn- reload
  "response, with its cookies for the whole site, as a script that reloads the page. A cookie without
  a path would only go to /next/auth."
  [response]
  (-> response
      (update :cookies update-vals #(assoc % :path "/"))
      (merge {:status 200 :headers {"Content-Type" "text/javascript"} :body "location.reload()"})))

(defn- post [form handler request]
  (let [{:keys [status body] :as response} (handler request)]
    (if-let [message (post-message form status body)]
      (flash form message)
      (reload response))))

(defn login-handler [request] (post :login auth/login-handler request))

(defn forgot-handler [request] (post :forgot auth/forgot-password-handler request))

(defn register-handler [request]
  (if-let [message (register-error (:params request))]
    (flash :register message)
    (post :register auth/register-handler request)))

(defn logout-handler [request]
  (reload (auth/logout-handler request)))

(defn check-handler
  "The flash message for a sign up or reset field the user left."
  [request]
  (let [{:keys [form field value]} (ds/data request)
        check #(check-message field (:status (% (assoc request :path-params {field value}))))]
    (case [form field]
      [:register :username] (flash :register (check auth/check-username-handler))
      [:register :email] (flash :register (check auth/check-email-handler))
      [:forgot :email] (if (valid-email? value)
                         {:status 204}
                         (flash :forgot "Please enter a valid email address"))
      {:status 204})))
