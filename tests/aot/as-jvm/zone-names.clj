;; The short names of time zones, also after the last transition that their files list.
(doseq [z ["America/New_York" "Europe/Dublin" "Australia/Sydney" "Asia/Kolkata" "UTC" "Europe/London" "Europe/Berlin" "Asia/Tokyo" "America/Los_Angeles"] y [26 80 126 181 250] m [0 6]]
  (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone z))
  (println z (str (java.util.Date. y m 1)) (.format (java.text.SimpleDateFormat. "z Z") (java.util.Date. y m 1))))
