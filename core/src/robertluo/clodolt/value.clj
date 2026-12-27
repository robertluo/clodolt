(ns robertluo.clodolt.value
  "A project's database as a value. What reads a project takes a connection;
  these stand in for one:

  - a `Value` is the project as it was at one moment, or would be after some
    effects (`robertluo.clodolt.effects`): it never changes;
  - a `Draft` is a value being made, by one thread, seen by nobody else.

  Both hold, beside the Datahike value of the project's database, what is
  not in it (yet): where the branches are, commits, operations, snapshots."
  (:import (clojure.lang IDeref)))

;; state: {:heads {branch commit}, :commits {id commit}, :ops [operation],
;; newest first, each perhaps a delay; :made {id commit}, those in no database;
;; :snapshots {id snapshot}, as `store` holds those not written}
(deftype Value [db state]
  IDeref (deref [_] db)
  Object (toString [_] "#<clodolt value>"))

;; state: an atom of a Value's, with :entries, what was done, oldest first
(deftype Draft [db state]
  IDeref (deref [_] db)
  Object (toString [_] "#<clodolt draft>"))

(defmethod print-method Value [x ^java.io.Writer w] (.write w (str x)))
(defmethod print-method Draft [x ^java.io.Writer w] (.write w (str x)))

(defn value? [x] (instance? Value x))
(defn draft? [x] (instance? Draft x))

(defn state-of
  "The state of value or draft `x`; nil for a connection."
  [x]
  (cond (value? x) (.-state ^Value x)
        (draft? x) @(.-state ^Draft x)))

(defn set-draft! "Makes `s` the state of draft `x`." [x s] (reset! (.-state ^Draft x) s) nil)

(defn update-draft! [x f & args] (apply swap! (.-state ^Draft x) f args))

(defn draft
  "A draft starting as value `v`."
  [v]
  (->Draft @v (atom (merge {:made {}} (update (state-of v) :heads force) {:entries []}))))

(defn writable!
  "Throws unless `conn` is a connection."
  [conn]
  (when (state-of conn)
    (throw (ex-info "A database value does not change: transact effects to its connection" {:type :forbidden}))))
