(defproject more-speech "0.1.0-SNAPSHOT"
  :description "FIXME: write description"
  :url "http://example.com/FIXME"
  :license {:name "Eclipse Public License"
            :url "http://www.eclipse.org/legal/epl-v10.html"}
  :dependencies [[org.clojure/clojure "1.12.0"]
                 [org.clojure/data.json "2.5.1"]
                 [org.clojure/core.async "1.8.741"]
                 [clojure.java-time "1.4.3"]
                 [cljfx "1.10.10" :exclusions [org.openjfx/javafx-controls
                                          org.openjfx/javafx-graphics
                                          org.openjfx/javafx-base
                                          org.openjfx/javafx-web
                                          org.openjfx/javafx-media]]
                 [org.openjfx/javafx-controls "21.0.13"]
                 [org.openjfx/javafx-graphics "21.0.13"]
                 [org.openjfx/javafx-base "21.0.13"]
                 [org.openjfx/javafx-web "21.0.13"]
                 [org.openjfx/javafx-media "21.0.13"]
                 [org.bouncycastle/bcprov-jdk18on "1.80"]
                 [com.xtdb/xtdb-core "1.24.5"]
                 [com.xtdb/xtdb-rocksdb "1.24.5"]
                 [org.slf4j/slf4j-api "2.0.17"]
                 [org.slf4j/slf4j-nop "2.0.17"]
                 [clj-http "3.13.1"]
                 [org.bovinegenius/exploding-fish "0.3.6"]
                 [org.clojure/test.check "1.1.1"]]
  :profiles {:dev {:dependencies [[speclj "3.14.1"]]}
             :uberjar {:aot :all}}
  :plugins [[speclj "3.14.1"]]
  :test-paths ["spec"]
  :main more-speech.core
  :java-source-paths ["java"]
)

