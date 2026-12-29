signature ICAL =
sig
  type vevent = { dtstart : string, rrule : string option, summary : string }

  (* Parse the DTSTART / RRULE / SUMMARY lines of the first VEVENT block, or of
     the whole input if it has no BEGIN:VEVENT.  Property parameters (TZID,
     VALUE, ...) are skipped. *)
  val parseVEvent : string -> vevent

  (* Expand the first `n` occurrences of an event's recurrence rule, returning
     each occurrence's DTSTART value.  Supports FREQ = DAILY|WEEKLY|MONTHLY|
     YEARLY with optional INTERVAL, COUNT and UNTIL.  Occurrence 0 is DTSTART
     itself; with no RRULE the singleton [DTSTART] is returned.  MONTHLY and
     YEARLY skip the months and years without DTSTART's day.  Raises Fail on
     a malformed DTSTART or rule, on BY* parts other than those that only
     repeat DTSTART (such as FREQ=WEEKLY;BYDAY= with its own weekday), and when an occurrence would fall after year 9999. *)
  val expandRRuleCount : vevent -> int -> string list
end
