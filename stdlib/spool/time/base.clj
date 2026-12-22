(ns spool.time.base
  "Core-owned aggregator for the base java.time API — the portable value types
  that compute from epoch arithmetic alone and need no OS timezone database or
  locale data: Instant, LocalDate/LocalTime/LocalDateTime, Duration, Period,
  Year/YearMonth/MonthDay, and the Month/DayOfWeek/Chrono* enums. Loaded on
  first use by the Java class providers in src/compiler/namespace.coil.

  Spool also supplies lazy providers for UTC instant formatters, fixed offsets
  and locale defaults. Programs using jolt-lang/time get its full providers
  for patterns, localized formatting, named zones and the tick API."
  (:require [spool.time.enums]
            [spool.time.local]
            [spool.time.amount]
            [spool.time.year]
            [spool.time.temporal]
            [spool.time.instant]))
