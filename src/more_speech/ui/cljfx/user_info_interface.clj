(ns more-speech.ui.cljfx.user-info-interface
  "Interface for showing a user profile window.

   The windows that open user profiles (users window, article panel,
   tabs) must not statically require the profile window implementation
   (more-speech.ui.cljfx.show-user-info), because that implementation
   offers the same actions back (trust, add-to-tab) and would create a
   circular namespace dependency. Callers call this multimethod; the
   single implementation registers itself with defmethod.")

; one implementation to break cycle.
(defmulti show-user-profile (fn [_id] :user-info))
