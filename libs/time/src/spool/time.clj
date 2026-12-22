(ns spool.time
  "Date and time for spool. Requiring this installs the java.time.* host shim
  (LocalDate, Instant, ZonedDateTime, Duration, DateTimeFormatter, …) as pure
  Clojure, over which juxt/tick provides the idiomatic API. Require tick.core (or
  tick.api) directly for the tick functions."
  (:require [spool.time.enums]
            [spool.time.local]
            [spool.time.amount]
            [spool.time.year]
            [spool.time.temporal]
            [spool.time.instant]
            [spool.time.zones]
            [spool.time.zoned]
            [spool.time.fmt]))
