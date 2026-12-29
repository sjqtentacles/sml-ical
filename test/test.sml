structure Tests = struct open Harness structure I = Ical
fun run () = let
  val sample = "BEGIN:VEVENT\nDTSTART:20240101T120000Z\nRRULE:FREQ=DAILY;COUNT=3\nSUMMARY:Daily\nEND:VEVENT\n"
  val ev = I.parseVEvent sample

  val () = section "VEVENT parse"
  val () = checkString "dtstart" ("20240101T120000Z", #dtstart ev)
  val () = checkString "summary" ("Daily", #summary ev)
  val () = checkBool   "has rrule" (true, Option.isSome (#rrule ev))

  val () = section "DAILY expansion (real dates)"
  val occ = I.expandRRuleCount ev 3
  val () = checkInt "3 occurrences" (3, List.length occ)
  val () = checkStringList "daily dates"
             (["20240101T120000Z","20240102T120000Z","20240103T120000Z"], occ)

  val () = section "leap-year rollover"
  (* Feb 28 2024 (leap) -> Feb 29 -> Mar 1 *)
  val febEv = { dtstart = "20240228T000000Z", rrule = SOME "FREQ=DAILY", summary = "" }
  val () = checkStringList "feb 29 appears"
             (["20240228T000000Z","20240229T000000Z","20240301T000000Z"],
              I.expandRRuleCount febEv 3)
  (* Non-leap 2023: Feb 28 -> Mar 1 directly *)
  val feb23 = { dtstart = "20230228T000000Z", rrule = SOME "FREQ=DAILY", summary = "" }
  val () = checkStringList "non-leap skips feb 29"
             (["20230228T000000Z","20230301T000000Z"],
              I.expandRRuleCount feb23 2)

  val () = section "WEEKLY / INTERVAL / MONTHLY / YEARLY"
  val wk = { dtstart = "20240101T000000Z", rrule = SOME "FREQ=WEEKLY", summary = "" }
  val () = checkStringList "weekly +7d"
             (["20240101T000000Z","20240108T000000Z","20240115T000000Z"],
              I.expandRRuleCount wk 3)
  val ev2 = { dtstart = "20240101T000000Z", rrule = SOME "FREQ=DAILY;INTERVAL=2", summary = "" }
  val () = checkStringList "interval=2 daily"
             (["20240101T000000Z","20240103T000000Z","20240105T000000Z"],
              I.expandRRuleCount ev2 3)
  val mo = { dtstart = "20240131T000000Z", rrule = SOME "FREQ=MONTHLY", summary = "" }
  val () = checkStringList "monthly skips short months"
             (["20240131T000000Z","20240331T000000Z","20240531T000000Z"],
              I.expandRRuleCount mo 3)
  val yr = { dtstart = "20240229T000000Z", rrule = SOME "FREQ=YEARLY", summary = "" }
  val () = checkStringList "yearly skips to the next leap day"
             (["20240229T000000Z","20280229T000000Z"],
              I.expandRRuleCount yr 2)

  val () = section "no RRULE"
  val noEv = { dtstart = "20240101T000000Z", rrule = NONE, summary = "x" }
  val () = checkStringList "single occurrence" (["20240101T000000Z"], I.expandRRuleCount noEv 5)

  (* ---- cross-compiler integer-overflow guards --------------------------- *)
  (* Int.fromString raises Overflow past 2^31 on MLton (32-bit int) while
     Poly/ML (63-bit) accepts it: a crash AND a byte-identical divergence.
     An oversized INTERVAL steps past year 9999, which raises the documented
     Fail, and must never raise Overflow. A malformed / truncated DTSTART must
     raise the documented Fail, never Overflow or Subscript. *)
  val () = section "overflow guard: oversized INTERVAL steps past year 9999"
  (* Classify the outcome of a thunk so we can assert "documented failure,
     never Overflow/Subscript". *)
  fun outcome thunk =
    (thunk (); "ok")
    handle Overflow => "overflow"
         | Subscript => "subscript"
         | Fail _ => "fail"
         | _ => "other"

  (* INTERVAL=2^31 (2147483648) — the boundary that overflows 32-bit int. *)
  val ivBoundary = { dtstart = "20240101T000000Z"
                   , rrule = SOME "FREQ=DAILY;INTERVAL=2147483648", summary = "" }
  val () = checkString "INTERVAL=2147483648 never raises Overflow"
             ("fail", outcome (fn () => I.expandRRuleCount ivBoundary 3))
  val () = checkStringList "INTERVAL=2147483648 still has the first occurrence"
             (["20240101T000000Z"], I.expandRRuleCount ivBoundary 1)

  (* INTERVAL with a 12-digit value — well past 2^31. *)
  val ivHuge = { dtstart = "20240101T000000Z"
               , rrule = SOME "FREQ=DAILY;INTERVAL=999999999999", summary = "" }
  val () = checkString "INTERVAL=999999999999 never raises Overflow"
             ("fail", outcome (fn () => I.expandRRuleCount ivHuge 3))
  val () = checkStringList "INTERVAL=999999999999 still has the first occurrence"
             (["20240101T000000Z"], I.expandRRuleCount ivHuge 1)

  (* A normal INTERVAL is unaffected by the guard. *)
  val ivOk = { dtstart = "20240101T000000Z"
             , rrule = SOME "FREQ=DAILY;INTERVAL=3", summary = "" }
  val () = checkStringList "INTERVAL=3 still steps by 3"
             (["20240101T000000Z","20240104T000000Z","20240107T000000Z"],
              I.expandRRuleCount ivOk 3)

  val () = section "overflow guard: malformed DTSTART raises documented Fail only"
  (* Truncated DTSTART (< 8 chars): documented Fail, never Subscript. *)
  val shortEv = { dtstart = "2024", rrule = NONE, summary = "" }
  val () = checkString "truncated DTSTART raises Fail, not Subscript/Overflow"
             ("fail", outcome (fn () => I.expandRRuleCount shortEv 1))
  (* Non-numeric DTSTART digits: documented Fail, never Overflow. *)
  val badEv = { dtstart = "xxxx0101T000000Z", rrule = NONE, summary = "" }
  val () = checkString "non-numeric DTSTART raises Fail, not Overflow"
             ("fail", outcome (fn () => I.expandRRuleCount badEv 1))

  fun expand dtstart rule n =
    I.expandRRuleCount { dtstart = dtstart, rrule = rule, summary = "" } n
  fun dates name (dtstart, rule, n) expected =
    checkStringList name (expected, expand dtstart (SOME rule) n)
  fun fails name (dtstart, rule, n) =
    checkString name ("fail", outcome (fn () => expand dtstart rule n))

  val () = section "COUNT and UNTIL"
  val () = dates "COUNT below n" ("20240101", "FREQ=DAILY;COUNT=2", 5) ["20240101","20240102"]
  val () = dates "COUNT above n" ("20240101", "FREQ=DAILY;COUNT=9", 2) ["20240101","20240102"]
  val () = dates "COUNT past 2^31" ("20240101", "FREQ=DAILY;COUNT=99999999999", 2)
             ["20240101","20240102"]
  val () = dates "UNTIL is inclusive" ("20240101", "FREQ=WEEKLY;UNTIL=20240115", 5)
             ["20240101","20240108","20240115"]
  val () = dates "UNTIL between occurrences" ("20240101", "FREQ=WEEKLY;UNTIL=20240114", 5)
             ["20240101","20240108"]
  val () = dates "UNTIL at the same time" ("20240101T120000Z", "FREQ=DAILY;UNTIL=20240102T120000Z", 5)
             ["20240101T120000Z","20240102T120000Z"]
  val () = dates "UNTIL one second earlier" ("20240101T120000Z", "FREQ=DAILY;UNTIL=20240102T115959Z", 5)
             ["20240101T120000Z"]
  val () = dates "UNTIL before DTSTART" ("20240101", "FREQ=DAILY;UNTIL=20231231", 5) []
  val () = dates "UNTIL stops before year 10000" ("99991230", "FREQ=DAILY;UNTIL=99991231", 5)
             ["99991230","99991231"]
  val () = fails "COUNT=0" ("20240101", SOME "FREQ=DAILY;COUNT=0", 1)
  val () = fails "malformed UNTIL" ("20240101", SOME "FREQ=DAILY;UNTIL=2024", 1)

  val () = section "rules that cannot be expanded raise Fail"
  val () = fails "BYDAY" ("20240101", SOME "FREQ=WEEKLY;BYDAY=MO,WE,FR", 3)
  val () = fails "BYMONTHDAY" ("20240101", SOME "BYMONTHDAY=15;FREQ=MONTHLY", 3)
  val () = fails "no FREQ" ("20240101", SOME "INTERVAL=2", 3)
  val () = dates "WKST is accepted" ("20240101", "FREQ=WEEKLY;WKST=SU", 2) ["20240101","20240108"]

  val () = section "BY* parts that repeat DTSTART are accepted"
  (* 1 January 2024 is a Monday *)
  val () = dates "WEEKLY;BYDAY=MO" ("20240101T090000Z", "FREQ=WEEKLY;BYDAY=MO", 3)
             ["20240101T090000Z","20240108T090000Z","20240115T090000Z"]
  val () = dates "MONTHLY;BYMONTHDAY=1" ("20240101T090000Z", "FREQ=MONTHLY;BYMONTHDAY=1", 3)
             ["20240101T090000Z","20240201T090000Z","20240301T090000Z"]
  val () = dates "YEARLY;BYMONTH=1;BYMONTHDAY=1"
             ("20240101T090000Z", "FREQ=YEARLY;BYMONTH=1;BYMONTHDAY=1", 3)
             ["20240101T090000Z","20250101T090000Z","20260101T090000Z"]
  val () = dates "YEARLY;BYMONTHDAY=31;BYMONTH=12"
             ("20241231", "FREQ=YEARLY;BYMONTHDAY=31;BYMONTH=12", 2) ["20241231","20251231"]
  val () = dates "YEARLY;BYMONTH=3" ("20240305", "FREQ=YEARLY;BYMONTH=3", 2)
             ["20240305","20250305"]
  val () = List.app
    (fn (d, wd) => dates (d ^ " is " ^ wd) (d, "FREQ=WEEKLY;BYDAY=" ^ wd, 1) [d])
    [ ("20240229","TH"), ("20240301","FR"), ("20231231","SU"), ("20000101","SA")
    , ("19000228","WE"), ("20250107","TU") ]
  val () = List.app
    (fn (d, rule) => fails (d ^ " " ^ rule) (d, SOME rule, 1))
    [ ("20240101","FREQ=WEEKLY;BYDAY=TU"), ("20240101","FREQ=WEEKLY;BYDAY=MO,TU")
    , ("20240101","FREQ=MONTHLY;BYDAY=MO"), ("20240101","FREQ=DAILY;BYDAY=MO")
    , ("20240101","FREQ=MONTHLY;BYMONTHDAY=2"), ("20240101","FREQ=MONTHLY;BYMONTHDAY=-1")
    , ("20240131","FREQ=MONTHLY;BYMONTHDAY=30"), ("20240101","FREQ=DAILY;BYMONTHDAY=1")
    , ("20240101","FREQ=MONTHLY;BYMONTH=1"), ("20240101","FREQ=YEARLY;BYMONTH=2")
    , ("20240101","FREQ=YEARLY;BYMONTHDAY=1")
    , ("20240101","FREQ=WEEKLY;BYDAY=MO;BYSETPOS=1"), ("20240101","FREQ=WEEKLY;BYDAY") ]

  val () = section "months and years without DTSTART's day are skipped"
  val () = dates "the 30th skips February" ("20230130", "FREQ=MONTHLY", 4)
             ["20230130","20230330","20230430","20230530"]
  val () = dates "the 29th skips February in a common year" ("20230129", "FREQ=MONTHLY", 3)
             ["20230129","20230329","20230429"]
  val () = dates "the 29th keeps February in a leap year" ("20240129", "FREQ=MONTHLY", 3)
             ["20240129","20240229","20240329"]
  val () = dates "every second month from the 31st" ("20240131", "FREQ=MONTHLY;INTERVAL=2", 4)
             ["20240131","20240331","20240531","20240731"]
  val () = dates "every third month from November 30" ("20241130", "FREQ=MONTHLY;INTERVAL=3", 4)
             ["20241130","20250530","20250830","20251130"]
  val () = dates "INTERVAL past a year" ("20241231", "FREQ=MONTHLY;INTERVAL=13", 3)
             ["20241231","20260131","20280331"]
  val () = dates "COUNT counts only real dates" ("20240131", "FREQ=MONTHLY;COUNT=3", 9)
             ["20240131","20240331","20240531"]
  val () = dates "UNTIL in a skipped month" ("20240131", "FREQ=MONTHLY;UNTIL=20240430", 9)
             ["20240131","20240331"]
  val () = dates "leap day across 2100" ("20960229", "FREQ=YEARLY", 2) ["20960229","21040229"]
  val () = dates "leap day every third year" ("20240229", "FREQ=YEARLY;INTERVAL=3", 2)
             ["20240229","20360229"]
  val () = dates "MONTHLY;BYMONTHDAY=31" ("20240131", "FREQ=MONTHLY;BYMONTHDAY=31", 2)
             ["20240131","20240331"]
  val () = dates "YEARLY;BYMONTH=2;BYMONTHDAY=29"
             ("20240229", "FREQ=YEARLY;BYMONTH=2;BYMONTHDAY=29", 2) ["20240229","20280229"]
  val () = dates "no later leap day before UNTIL" ("99960229", "FREQ=YEARLY;UNTIL=99991231", 5)
             ["99960229"]
  val () = fails "no later leap day before year 10000" ("99960229", SOME "FREQ=YEARLY", 2)

  val () = section "INTERVAL must be a positive integer"
  val () = List.app
    (fn iv => fails ("INTERVAL=" ^ iv) ("20240101", SOME ("FREQ=DAILY;INTERVAL=" ^ iv), 3))
    ["0", "2x", "abc", "", "+2", "-1", "~1"]

  val () = section "large INTERVAL gives the same result on both compilers"
  val () = List.app
    (fn (freq, iv) =>
       let val rule = "FREQ=" ^ freq ^ ";INTERVAL=" ^ iv
       in dates (rule ^ " n=1") ("20240101", rule, 1) ["20240101"];
          fails (rule ^ " n=2") ("20240101", SOME rule, 2)
       end)
    [("YEARLY", "2147483647"), ("MONTHLY", "2147483647"),
     ("WEEKLY", "400000000"), ("DAILY", "2147483647")]
  val () = dates "largest yearly step" ("00010101", "FREQ=YEARLY;INTERVAL=9998", 2)
             ["00010101","99990101"]
  val () = fails "one year more" ("00010101", SOME "FREQ=YEARLY;INTERVAL=9999", 2)
  val () = fails "daily past year 9999" ("99991231", SOME "FREQ=DAILY", 2)

  val () = section "DTSTART must be a real date"
  val () = List.app (fn d => fails d (d, NONE, 1))
    ["2024-01-01", "-0240101", " 0240101", "20240100", "20240199", "20240001",
     "20241301", "20230229", "20240431"]
  val () = checkStringList "leap day accepted" (["20240229"], expand "20240229" NONE 1)

  val () = section "parseVEvent on real .ics input"
  val ics = String.concatWith "\r\n"
    [ "BEGIN:VCALENDAR", "BEGIN:VTIMEZONE", "TZID:Europe/Paris", "BEGIN:STANDARD"
    , "DTSTART:19701025T030000", "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU"
    , "END:STANDARD", "END:VTIMEZONE", "BEGIN:VEVENT", "BEGIN:VALARM"
    , "SUMMARY:alarm", "END:VALARM", "DTSTART;TZID=Europe/Paris:20240101T090000"
    , "SUMMARY;ALTREP=\"http://x/y\";LANGUAGE=en:Lunch: noon", "END:VEVENT"
    , "BEGIN:VEVENT", "DTSTART:20250101", "RRULE:FREQ=DAILY", "END:VEVENT"
    , "END:VCALENDAR", "" ]
  val icsEv = I.parseVEvent ics
  val () = checkString "dtstart of the first VEVENT" ("20240101T090000", #dtstart icsEv)
  val () = checkBool "no rrule from other components" (false, Option.isSome (#rrule icsEv))
  val () = checkString "summary with parameters" ("Lunch: noon", #summary icsEv)
  val bare = I.parseVEvent "DTSTART;VALUE=DATE:20240101\r\nRRULE:FREQ=DAILY\r\nSUMMARY:x\r\n"
  val () = checkString "bare lines: dtstart" ("20240101", #dtstart bare)
  val () = checkString "bare lines: rrule" ("FREQ=DAILY", Option.getOpt (#rrule bare, "none"))
  val () = checkString "bare lines: summary" ("x", #summary bare)
  val () = List.app
    (fn (name, first, last) =>
       let val v = I.parseVEvent (first ^ "\nDTSTART:20240101\nSUMMARY:a\n" ^ last ^ "\n")
       in checkString (name ^ ": dtstart") ("20240101", #dtstart v);
          checkString (name ^ ": summary") ("a", #summary v)
       end)
    [ ("VTODO only", "BEGIN:VTODO", "END:VTODO")
    , ("bare VCALENDAR", "BEGIN:VCALENDAR", "END:VCALENDAR")
    , ("trailing space", "BEGIN:VEVENT ", "END:VEVENT ") ]
  val () = checkString "BEGIN:VEVENT with a trailing blank still selects the event" ("20240101",
             #dtstart (I.parseVEvent
               "BEGIN:VTODO\nDTSTART:19990101\nEND:VTODO\nBEGIN:VEVENT\t\nDTSTART:20240101\nEND:VEVENT\n"))
  val () = checkString "other names are not matched" ("", #dtstart (I.parseVEvent "DTSTARTX:1\n"))

  val () = section "names and rule values in any case"
  val () = dates "freq value" ("20240101", "FREQ=daily", 2) ["20240101","20240102"]
  val () = dates "part names" ("20240101", "freq=Weekly;Interval=2;Count=2", 5)
             ["20240101","20240115"]
  val () = dates "BY* part" ("20240101", "freq=weekly;byday=mo", 2) ["20240101","20240108"]
  val () = fails "unsupported BY* part" ("20240101", SOME "freq=weekly;byday=tu", 2)
  val () = dates "UNTIL and a lower-case t" ("20240101t120000", "freq=daily;until=20240102t110000z", 5)
             ["20240101t120000"]
  val () = dates "oversized INTERVAL with UNTIL" ("20240101", "FREQ=DAILY;INTERVAL=2147483648;UNTIL=20240105", 5)
             ["20240101"]
  val low = I.parseVEvent (String.concatWith "\r\n"
    [ "begin:vtodo", "dtstart:19990101", "end:vtodo", "begin:vevent", "begin:valarm"
    , "summary:alarm", "end:valarm", "dtstart;value=date:20240101"
    , "rrule:freq=daily", "Summary:Lunch", "end:vevent", "dtstart:20250101", "" ])
  val () = checkString "lower-case dtstart" ("20240101", #dtstart low)
  val () = checkString "rrule is returned as written"
             ("freq=daily", Option.getOpt (#rrule low, "none"))
  val () = checkString "summary keeps its case" ("Lunch", #summary low)

  (* the vendored sml-tzdb, whole; expected values from Python's zoneinfo *)
  val () = section "vendored time zones"
  val () = List.app
    (fn (zone, (y, m, d), expected) =>
       checkString (zone ^ " " ^ Int.toString y ^ "/" ^ Int.toString m ^ "/" ^ Int.toString d)
         (expected, Tzdb.utcOffset zone {year = y, month = m, day = d, hour = 12, minute = 0}))
    [ ("UTC", (2024, 7, 1), "+0000")
    , ("America/New_York", (2024, 3, 9), "-0500"), ("America/New_York", (2024, 3, 10), "-0400")
    , ("America/New_York", (2024, 11, 2), "-0400"), ("America/New_York", (2024, 11, 4), "-0500")
    , ("Europe/Paris", (2024, 1, 1), "+0100"), ("Europe/Paris", (2024, 7, 1), "+0200")
    , ("Asia/Kolkata", (2024, 1, 1), "+0530") ]
in Harness.run () end end
