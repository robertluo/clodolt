(ns robertluo.clodolt.value
  "A project's database as a value. What reads a project takes a connection;
  a `Value` stands in for one: the project as it was at one moment, or would
  be after some effects (`robertluo.clodolt.effects`). It never changes. It
  holds, beside the Datahike value of the project's database, the state that
  `robertluo.clodolt.changes` works on, with what is not in the database (yet)."
  (:import (clojure.lang IDeref)))

;; state: that of `changes`, and :snapshots {id snapshot}, as `store` holds those
;; not written; :settings {name value}, those set since
(deftype Value [db state]
  IDeref (deref [_] db)
  Object (toString [_] "#<clodolt value>"))

(defmethod print-method Value [x ^java.io.Writer w] (.write w (str x)))

(defn value? [x] (instance? Value x))

(defn state-of
  "The state of value `x`; nil for a connection."
  [x]
  (when (value? x) (.-state ^Value x)))

(defn stored?
  "Whether value `x` is all in the database: one that effects were tried on holds
  more than what is read from there, which is told late, by delays."
  [x]
  (let [state (state-of x)]
    (and (= #{:heads :commits :ops} (set (keys state))) (every? delay? (vals state)))))

(defn writable!
  "Throws unless `conn` is a connection."
  [conn]
  (when (value? conn)
    (throw (ex-info "A database value does not change: transact effects to its connection" {:type :forbidden}))))
