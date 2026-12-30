(ns omkamra.xmp.formats.quirks
  "`libxmp`'s hardcoded \"known module\" table, applied after a loader has run.

  `libxmp`'s load epilogue (`libxmp_load_epilogue`) resets the player mode to
  `XMP_MODE_AUTO`, calls `module_quirks` — which MD5s the whole file and matches
  it against this table of named modules, each carrying player `flags` and/or a
  `mode` — and then calls `libxmp_set_player_mode`, which *replaces* the
  loader's `c4rate`, `quirk`, `flow_mode`, `read_event_type` and `period_type`
  for that mode. A file in the table therefore plays differently from what its
  own header details decided, and the loader is not where to look (`XMP-T15`).

  The table is `load_helpers.c`'s `mq[]`, transcribed (the commented-out entries
  are not in the compiled array). `:flags` are libxmp's *player* flags
  (`XMP_FLAGS_VBLANK`, `XMP_FLAGS_FIXLOOP`) which this kernel does not model at
  all and deliberately does not pretend to: they are recorded so a future reader
  can see which files carry them, and nothing is applied from them."
  (:require [omkamra.xmp.md5 :as md5]))

(def table
  "MD5 hex -> `{:flags #{…} :mode …}` — `libxmp`'s `mq[]`."
  {"366ec0fa962aebee034aa2dbaa49aaea" {:flags #{} :mode :protracker}
   "93f146aeb758c39d8b5fbc98bf237a43" {:flags #{:fixloop}}
   "e998012c700eb43af0321711305829b2" {:flags #{} :mode :noisetracker}
   "516e8dcc357d50dea985bebf902e42dc" {:flags #{} :mode :noisetracker}
   "5d3e1e08285212c71764957598e695c1" {:flags #{} :mode :st3}
   "97a37d30d7ae6d50c962e9d8871b7e8a" {:flags #{} :mode :protracker}
   "db612244398574e9fa11b8fb87e8dec5" {:flags #{:vblank}}
   "9adbb209071c4482c5df8352cc739f20" {:flags #{:vblank}}
   "312c3daa5f1a54449df7c4418ac50102" {:flags #{:vblank}}
   "31c30e32fc9995d29720b3775005fea5" {:flags #{:vblank}}
   "6ef978c180ae5106057c6ed0267efe3d" {:flags #{:vblank}}
   "ff0be026c631b59b948394997e247cdd" {:flags #{:vblank}}
   "5bff2fb8ef3cbe55a8e2a7cf5cbdddb2" {:flags #{:vblank}}
   "e56e312f6280c19d2f2454f3893f946c" {:flags #{:vblank}}
   "6bce399475420674d283bc5e7b421fa0" {:flags #{:vblank}}
   "2377181d219b418fc1b4f4f822ddd8b6" {:flags #{:vblank}}
   "d8c2bbe611d05c028e3bcb7c4a7d43a0" {:flags #{:vblank}}
   "361819a49da2a26f5860c4d90da29f49" {:flags #{:vblank}}
   "7e6944b6380d2714705d44cecedd3731" {:flags #{:vblank}}
   "11e96f62e1c3c5cc3bafea694bce5fec" {:flags #{:vblank}}
   "068e6901498fbd0ffcb78f2a91e18be8" {:flags #{:vblank}}
   "71df11ac5dec07f8106f288d4759549b" {:flags #{:vblank}}
   "ca378c0e874f1ecda3e98bdd11468d69" {:flags #{:vblank}}})

(defn known
  "The table entry for `buffer`'s MD5, or nil."
  [buffer]
  (get table (md5/md5-hex buffer)))

(defn player-mode
  "The `XMP_MODE_*` `libxmp` would apply to `buffer`, as a keyword, or nil."
  [buffer]
  (:mode (known buffer)))

(def mode-tracker
  "Which tracker's behaviour a mode stands for — `libxmp_set_player_mode`'s
  three named modes, as the tracker-table keys `mod/tracker-behaviour` uses."
  {:protracker :protracker
   :noisetracker :noisetracker
   :st3 :screamtracker3})

(defn apply-mode
  "`behaviour` (what the loader chose) with `mode-behaviour` (what
  `mod/tracker-behaviour` gives for `mode-tracker`'s tracker) replacing the
  facts `libxmp_set_player_mode` replaces.

  `:name` and `:fullrep?` are *kept*: the mode is applied in the load epilogue,
  after the samples have been read, so it cannot change whether a sample got
  `SAMPLE_FLAG_FULLREP` (`:loop-full`) — only the player's view of the module."
  [behaviour mode-behaviour]
  (merge behaviour (select-keys mode-behaviour
                                [:quirks :c4-rate :read-event-type :flow-mode :flags])))
