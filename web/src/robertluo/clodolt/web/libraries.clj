(ns robertluo.clodolt.web.libraries
  "What the compiler makes of the libraries that `libraries.cljs` requires.")

(defn copied
  "The form of {namespace {name var}} for the interpreter, of namespaces
  `required`, what they are had by aside."
  {:examples {['[sci.core m.a m.a] '#{sci.core}] '{(quote m.a) (sci.core/copy-ns m.a (sci.core/create-ns (quote m.a)))}}}
  [required but]
  (into {} (for [n (distinct required) :when (not (but n))]
             [(list 'quote n) (list 'sci.core/copy-ns n (list 'sci.core/create-ns (list 'quote n)))])))

(defmacro of-required
  "What the namespace this is in requires, but for SCI, what the compiler adds and
  itself."
  []
  (let [{:keys [name requires]} (:ns &env)]
    (copied (vals requires) #{'sci.core 'cljs.core 'goog name})))
