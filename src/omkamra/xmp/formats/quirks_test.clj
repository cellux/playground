(ns omkamra.xmp.formats.quirks-test
  "`libxmp`'s known-module table, and the MD5 it is keyed on.

  The MD5 vectors live here rather than beside `omkamra.xmp.md5` because the
  table is that namespace's only caller: RFC 1321's own vectors are what says
  the digest is the reference's, and the table's *shape* is what says a mode
  cannot be mistyped into it. The end-to-end check — that the file libxmp
  actually lists is identified as libxmp identifies it — needs the gitignored
  `test-modules/` and is in `real-modules-test`."
  (:require [clojure.test :refer [deftest is testing]]
            [omkamra.xmp.formats.quirks :as quirks]
            [omkamra.xmp.md5 :as md5]))

(def ^:private rfc-1321
  "RFC 1321's test suite, `[digest input]`."
  [["d41d8cd98f00b204e9800998ecf8427e" ""]
   ["0cc175b9c0f1b6a831c399e269772661" "a"]
   ["900150983cd24fb0d6963f7d28e17f72" "abc"]
   ["f96b697d7cb7938d525a2f31aaf161d0" "message digest"]
   ["c3fcd3d76192e4007dfb496cca67e13b" "abcdefghijklmnopqrstuvwxyz"]
   ["d174ab98d277d9f5a5611c2c9f419d9f"
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"]
   ["57edf4a22be3c955ac49da2e2107b67a"
    (apply str (repeat 8 "1234567890"))]])

(deftest the-digest-is-the-references-own
  (doseq [[digest input] rfc-1321]
    (testing (str "MD5 of " (pr-str (subs input 0 (min 40 (count input)))))
      (is (= digest (md5/md5-hex (.getBytes ^String input "UTF-8")))))))

(deftest the-padding-is-right-at-every-block-boundary
  ;; One implementation, but the boundaries are where it breaks: 55, 56 and 64
  ;; are where the `0x80` and the length word move between blocks. The JVM's own
  ;; digest is the second opinion — `java.security` is the one thing a browser
  ;; does not have, so this is the only place a reference MD5 is available at
  ;; all, and it is not the code under test.
  (let [jvm-md5 (fn [^bytes b]
                  (apply str (map #(format "%02x" (bit-and 0xff %))
                                  (.digest (java.security.MessageDigest/getInstance "MD5") b))))]
    (doseq [n (range 0 130)]
      (let [b (.getBytes (apply str (repeat n "x")) "UTF-8")]
        (is (= (jvm-md5 b) (md5/md5-hex b)) (str n " bytes"))))))

(deftest the-table-is-transcribed-and-well-formed
  (is (pos? (count quirks/table)) "the table has entries")
  (doseq [[digest {:keys [mode flags]}] quirks/table]
    (testing digest
      (is (re-matches #"[0-9a-f]{32}" digest) "an MD5 hex key")
      (is (contains? #{nil :protracker :noisetracker :st3} mode)
          "a mode `libxmp_set_player_mode` knows, or none")
      (is (every? #{:vblank :fixloop} flags) "a player flag, or none"))))

(deftest a-mode-replaces-the-players-view-and-not-the-loaders
  ;; `libxmp_set_player_mode` runs in the load epilogue, after the samples were
  ;; read, so it cannot change `:fullrep?` (SAMPLE_FLAG_FULLREP), which is what
  ;; `SAMPLE_FLAG_FULLREP` needed at load time.
  (let [loader {:name "Fast Tracker M.K." :quirks #{} :flags #{}
                :c4-rate 8363 :read-event-type :ft2 :flow-mode #{} :fullrep? false}
        mode-behaviour {:name "Protracker" :quirks #{:protracker}
                        :flags #{:amiga-mod-range} :c4-rate 8287
                        :read-event-type :mod :flow-mode #{} :fullrep? true}]
    (is (= {:name "Fast Tracker M.K." :quirks #{:protracker}
            :flags #{:amiga-mod-range} :c4-rate 8287 :read-event-type :mod
            :flow-mode #{} :fullrep? false}
           (quirks/apply-mode loader mode-behaviour))
        "the player's facts are the mode's, the loader's name and full-repeat flag stay")))
