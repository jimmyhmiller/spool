(ns spool.time.base
  "Core-owned aggregator for the base java.time API — the portable value types
  that compute from epoch arithmetic alone and need no OS timezone database or
  locale data: Instant, LocalDate/LocalTime/LocalDateTime, Duration, Period,
  Year/YearMonth/MonthDay, and the Month/DayOfWeek/Chrono* enums. Loaded on
  first use by the Java class providers in src/compiler/namespace.coil.

  The rest of java.time is loaded the same way when it is needed: zones and
  clocks from spool.time.zone, formatters from spool.time.format, the fields
  of weeks and quarters from spool.time.fields."
  (:require [spool.time.enums]
            [spool.time.local]
            [spool.time.amount]
            [spool.time.year]
            [spool.time.temporal]
            [spool.time.instant]))
