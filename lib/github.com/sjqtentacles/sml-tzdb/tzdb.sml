(* tzdb.sml — small hand-coded IANA timezone offset table with exact,
   weekday-based DST transitions. *)

structure TzRules =
struct
  (* Sakamoto's algorithm: day of week for a Gregorian date. 0 = Sunday. *)
  fun monthTerm m =
    case m of
        1 => 0 | 2 => 3 | 3 => 2 | 4 => 5 | 5 => 0 | 6 => 3
      | 7 => 5 | 8 => 1 | 9 => 4 | 10 => 6 | 11 => 2 | 12 => 4
      | _ => 0
  fun dayOfWeek (y, m, d) =
    let
      (* the calendar repeats every 400 years (146097 days, a multiple of 7);
         reducing first keeps the sum inside a 32-bit int for any year *)
      val y400 = y mod 400
      val y' = if m < 3 then y400 - 1 else y400
    in
      (y' + y' div 4 - y' div 100 + y' div 400 + monthTerm m + d) mod 7
    end

  (* day-of-month of the first Sunday on or after (year, month, day); the
     caller makes sure it does not run past the end of the month *)
  fun sundayFrom (year, month, day) =
    day + (7 - dayOfWeek (year, month, day)) mod 7

  (* day-of-month of the nth Sunday (n>=1) in (year, month) *)
  fun nthSunday (year, month, n) =
    let
      val firstDow = dayOfWeek (year, month, 1)   (* dow of the 1st *)
      (* days to add to reach the first Sunday (dow 0) *)
      val firstSunday = 1 + ((7 - firstDow) mod 7)
    in firstSunday + (n - 1) * 7 end

  fun daysInMonth (year, month) =
    case month of
        1 => 31 | 3 => 31 | 5 => 31 | 7 => 31 | 8 => 31 | 10 => 31 | 12 => 31
      | 4 => 30 | 6 => 30 | 9 => 30 | 11 => 30
      | 2 => if (year mod 4 = 0 andalso year mod 100 <> 0) orelse year mod 400 = 0 then 29 else 28
      | _ => 30

  (* day-of-month of the last Sunday in (year, month) *)
  fun lastSunday (year, month) =
    let
      val dim = daysInMonth (year, month)
      val lastDow = dayOfWeek (year, month, dim)
    in dim - lastDow end

  (* Is (month, day, hour) at or after a transition at (tMonth, tDay, tHour)
     and strictly before the end transition (eMonth, eDay, eHour)?  All times
     are local wall-clock for the comparison. *)
  fun afterOrEq ((month, day, hour), (tm, td, th)) =
    month > tm
    orelse (month = tm andalso day > td)
    orelse (month = tm andalso day = td andalso hour >= th)

  fun beforeT ((month, day, hour), (em, ed, eh)) =
    month < em
    orelse (month = em andalso day < ed)
    orelse (month = em andalso day = ed andalso hour < eh)

  fun within ({ year=_, month, day, hour, minute=_ }, start, stop) =
    afterOrEq ((month, day, hour), start) andalso beforeT ((month, day, hour), stop)

  (* US, all changes at 02:00 wall clock. 2007 on: 2nd Sunday of March to 1st
     Sunday of November. Before that DST ended on the last Sunday of October
     and began on the 1st Sunday of April (1987-2006) or the last Sunday of
     April (to 1986), with early starts in 1974 and 1975. *)
  fun isDstUS (inst as { year, month=_, day=_, hour=_, minute=_ }) =
    let
      val start =
        if year >= 2007 then (3, nthSunday (year, 3, 2), 2)
        else if year >= 1987 then (4, nthSunday (year, 4, 1), 2)
        else if year = 1975 then (2, 23, 2)
        else if year = 1974 then (1, 6, 2)
        else (4, lastSunday (year, 4), 2)
      val stop =
        if year >= 2007 then (11, nthSunday (year, 11, 1), 2)
        else (10, lastSunday (year, 10), 2)
    in within (inst, start, stop) end

  (* EU: last Sunday of March .. last Sunday of October. The switch is at
     01:00 UTC; we compare in local wall-clock at 02:00 for these zones, which
     is correct for any instant not within the transition hour. These are the
     common rules from 1996; see the national ones below for earlier years. *)
  fun isDstEU (inst as { year, month=_, day=_, hour=_, minute=_ }) =
    within (inst, (3, lastSunday (year, 3), 2), (10, lastSunday (year, 10), 2))

  (* France from 1976 and Germany from 1980, up to 1995; no DST before that *)
  fun isDstContinental (firstYear, inst as { year, month=_, day=_, hour=_, minute=_ }) =
    if year >= 1996 then isDstEU inst
    else if year < firstYear then false
    else if year = 1976 then within (inst, (3, 28, 1), (9, 26, 1))
    else
      within (inst,
              if year >= 1981 then (3, lastSunday (year, 3), 2)
              else (4, nthSunday (year, 4, 1), 2),
              if year = 1978 then (10, 1, 2)
              else (9, lastSunday (year, 9), 2))

  (* UK summer time from 1972. Before 1971-10-31 clocks stood at +01:00 all
     year (British Standard Time), which is not DST: see `britishStandard`. *)
  fun isDstUK (inst as { year, month=_, day=_, hour=_, minute=_ }) =
    if year >= 1996 then isDstEU inst
    else if year < 1972 then false
    else
      within (inst,
              if year >= 1981 then (3, lastSunday (year, 3), 2)
              else (3, sundayFrom (year, 3, 16), 2),
              (10, sundayFrom (year, 10, if year >= 1990 then 22 else 23), 2))

  fun britishStandard { year, month, day, hour, minute=_ } =
    year < 1971
    orelse (year = 1971 andalso beforeT ((month, day, hour), (10, 31, 2)))

  (* China observed DST in 1986-1991 only *)
  fun isDstChina (inst as { year, month=_, day=_, hour=_, minute=_ }) =
    year >= 1986 andalso year <= 1991
    andalso within (inst,
                    if year = 1986 then (5, 4, 2) else (4, sundayFrom (year, 4, 11), 2),
                    (9, sundayFrom (year, 9, 11), 2))

  datatype dst = Fixed | US | EU

  (* zone -> (standardOffsetMin, dstKind, stdAbbrev, dstAbbrev) *)
  fun info "UTC" = SOME (0, Fixed, "UTC", "UTC")
    | info "America/New_York" = SOME (~300, US, "EST", "EDT")
    | info "America/Chicago"  = SOME (~360, US, "CST", "CDT")
    | info "America/Denver"   = SOME (~420, US, "MST", "MDT")
    | info "America/Los_Angeles" = SOME (~480, US, "PST", "PDT")
    | info "Europe/London"    = SOME (0,   EU, "GMT", "BST")
    | info "Europe/Paris"     = SOME (60,  EU, "CET", "CEST")
    | info "Europe/Berlin"    = SOME (60,  EU, "CET", "CEST")
    | info "Asia/Kolkata"     = SOME (330, Fixed, "IST", "IST")
    | info "Asia/Tokyo"       = SOME (540, Fixed, "JST", "JST")
    | info "Asia/Shanghai"    = SOME (480, Fixed, "CST", "CDT")
    | info _ = NONE

  val zones =
    ["UTC", "America/New_York", "America/Chicago", "America/Denver",
     "America/Los_Angeles", "Europe/London", "Europe/Paris", "Europe/Berlin",
     "Asia/Kolkata", "Asia/Tokyo", "Asia/Shanghai"]

  (* first year from which the rules above reproduce the zone's history *)
  fun validFrom "UTC" = NONE
    | validFrom "Asia/Kolkata" = SOME 1946
    | validFrom "Asia/Tokyo" = SOME 1952
    | validFrom zone = if Option.isSome (info zone) then SOME 1970 else NONE

  fun dstActive (zone, kind, inst) =
    case (zone, kind) of
        ("Europe/London", _) => isDstUK inst
      | ("Europe/Paris", _)  => isDstContinental (1976, inst)
      | ("Europe/Berlin", _) => isDstContinental (1980, inst)
      | ("Asia/Shanghai", _) => isDstChina inst
      | (_, Fixed) => false
      | (_, US) => isDstUS inst
      | (_, EU) => isDstEU inst

  (* (offset in minutes, DST in effect, abbreviation) *)
  fun resolve zone inst =
    case info zone of
        NONE => (0, false, "UTC")
      | SOME (std, kind, stdName, dstName) =>
          if dstActive (zone, kind, inst) then (std + 60, true, dstName)
          else if zone = "Europe/London" andalso britishStandard inst
          then (60, false, "BST")
          else (std, false, stdName)

  fun lookup zone inst = #1 (resolve zone inst)
end

structure Tzdb :> TZDB =
struct
  type zone = string
  type instant = { year : int, month : int, day : int, hour : int, minute : int }

  fun offsetMinutes zone inst = TzRules.lookup zone inst

  fun pad2 n = if n < 10 then "0" ^ Int.toString n else Int.toString n

  fun utcOffset zone inst =
    let
      val m = offsetMinutes zone inst
      val sign = if m >= 0 then "+" else "-"
      val absM = Int.abs m
      val hh = absM div 60
      val mm = absM mod 60
    in sign ^ pad2 hh ^ pad2 mm end

  fun isDst zone inst = #2 (TzRules.resolve zone inst)

  fun abbreviation zone inst = #3 (TzRules.resolve zone inst)

  val validFrom = TzRules.validFrom

  fun listZones () = TzRules.zones

  fun knownZone zone = Option.isSome (TzRules.info zone)
end
