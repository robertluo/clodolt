(ns robertluo.clodolt.web.libraries
  "The libraries that pages a project brings may require (docs/views.md, 6),
  compiled into the interpreter's module. To add one: a line here, its
  dependency in deps.edn, and `bb web-build`. Functions of one are had so, not
  its macros."
  (:require [medley.core]
            [sci.core])
  (:require-macros [robertluo.clodolt.web.libraries :refer [of-required]]))

(def compiled "{namespace {name var}}, as SCI takes them." (of-required))
