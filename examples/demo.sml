(* demo.sml - parse a VEVENT block and expand its RRULE into concrete
   occurrence dates, including leap-year and short-month clamping.
   Deterministic: pure date arithmetic, no wall-clock reads. *)

structure I = Ical

val () = print "Parse a VEVENT block:\n"
val block = "BEGIN:VEVENT\nDTSTART:20240229T090000Z\nRRULE:FREQ=MONTHLY\nSUMMARY:Monthly sync\nEND:VEVENT\n"
val ev = I.parseVEvent block
val () = print ("  dtstart = " ^ #dtstart ev ^ "\n")
val () = print ("  summary = " ^ #summary ev ^ "\n")
val () = print ("  rrule   = " ^ (case #rrule ev of SOME r => r | NONE => "(none)") ^ "\n")

val () = print "\nMONTHLY recurrence, 5 occurrences (leap-day clamping):\n"
val occ = I.expandRRuleCount ev 5
val () = List.app (fn d => print ("  " ^ d ^ "\n")) occ

val () = print "\nWEEKLY with INTERVAL=2, 4 occurrences:\n"
val wk = { dtstart = "20240101T000000Z", rrule = SOME "FREQ=WEEKLY;INTERVAL=2", summary = "Biweekly" }
val () = List.app (fn d => print ("  " ^ d ^ "\n")) (I.expandRRuleCount wk 4)

val () = print "\nNo RRULE (singleton):\n"
val single = { dtstart = "20240615T120000Z", rrule = NONE, summary = "One-off" }
val () = List.app (fn d => print ("  " ^ d ^ "\n")) (I.expandRRuleCount single 3)
