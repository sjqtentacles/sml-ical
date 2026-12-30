structure Ical :> ICAL =
struct
  type vevent = { dtstart : string, rrule : string option, summary : string }

  (* Content lines end in CRLF (RFC 5545 3.1); a bare LF is accepted too. *)
  fun lines s =
    let
      fun dropCR l =
        if String.isSuffix "\r" l then String.substring (l, 0, String.size l - 1)
        else l
    in List.map dropCR (String.tokens (fn c => c = #"\n") s) end

  (* Names and enumerated values are case-insensitive (RFC 5545 section 2). *)
  val upper = String.map Char.toUpper

  (* `pref` must be in upper case. *)
  fun hasPrefix pref s =
    String.size s >= String.size pref
    andalso upper (String.substring (s, 0, String.size pref)) = pref

  (* The property lines of the first VEVENT, without those of components nested
     in it (VALARM). Input with no BEGIN:VEVENT is searched whole, whatever
     else it contains. *)
  fun eventLines s =
    let
      val ls = lines s
      fun isBlank c = c = #" " orelse c = #"\t"
      fun trimmed l = Substring.string (Substring.dropr isBlank (Substring.full l))
      fun fromEvent [] = NONE
        | fromEvent (l :: rest) =
            if upper (trimmed l) = "BEGIN:VEVENT" then SOME rest else fromEvent rest
      fun own (_, [], acc) = List.rev acc
        | own (depth, l :: rest, acc) =
            if hasPrefix "BEGIN:" l then own (depth + 1, rest, acc)
            else if hasPrefix "END:" l then
              if depth = 0 then List.rev acc else own (depth - 1, rest, acc)
            else own (depth, rest, if depth = 0 then l :: acc else acc)
    in
      case fromEvent ls of
          SOME rest => own (0, rest, [])
        | NONE => ls
    end

  (* The value of "KEY:value" or "KEY;param=...:value"; the value starts after
     the first ':' outside a quoted parameter value. *)
  fun lineValue key line =
    let
      val n = String.size line
      fun value (i, quoted) =
        if i >= n then NONE
        else
          case String.sub (line, i) of
              #"\"" => value (i + 1, not quoted)
            | #":" => if quoted then value (i + 1, quoted)
                      else SOME (String.extract (line, i + 1, NONE))
            | _ => value (i + 1, quoted)
      val k = String.size key
    in
      if hasPrefix (key ^ ":") line orelse hasPrefix (key ^ ";") line
      then value (k, false) else NONE
    end

  fun parseVEvent s =
    let
      val ls = eventLines s
      fun find _ [] = NONE
        | find key (l :: rest) =
            (case lineValue key l of NONE => find key rest | found => found)
    in
      { dtstart = Option.getOpt (find "DTSTART" ls, "")
      , rrule = find "RRULE" ls
      , summary = Option.getOpt (find "SUMMARY" ls, "") }
    end

  (* ---- RRULE expansion -------------------------------------------------- *)

  (* Look up "KEY=value" inside a ';'-separated RRULE body. *)
  fun rruleParam rrule key =
    let
      val parts = String.tokens (fn c => c = #";") rrule
      val pref  = key ^ "="
    in
      case List.find (fn p => String.isPrefix pref p) parts of
          SOME p => SOME (String.extract (p, String.size pref, NONE))
        | NONE => NONE
    end

  fun isLeap y = (y mod 4 = 0 andalso y mod 100 <> 0) orelse y mod 400 = 0

  fun daysInMonth (y, m) =
    case m of
        1 => 31 | 2 => (if isLeap y then 29 else 28) | 3 => 31 | 4 => 30
      | 5 => 31 | 6 => 30 | 7 => 31 | 8 => 31 | 9 => 30 | 10 => 31
      | 11 => 30 | 12 => 31 | _ => raise Fail "bad month"

  (* Advance (y,m,d) by one day, rolling month/year over. *)
  fun nextDay (y, m, d) =
    if d < daysInMonth (y, m) then (y, m, d + 1)
    else if m < 12 then (y, m + 1, 1)
    else (y + 1, 1, 1)

  fun addDays ymd 0 = ymd
    | addDays ymd k = addDays (nextDay ymd) (k - 1)

  (* Advance by k months, k > 0, until the day exists: RFC 5545 section 3.3.10
     skips an invalid date such as February 30. The search ends, at the latest
     past year 9999, as the caller rejects those years anyway. *)
  fun addMonths (y, m, d) k =
    let
      val m0 = m - 1 + k
      val (y', m') = (y + m0 div 12, m0 mod 12 + 1)
    in
      if y' > 9999 orelse d <= daysInMonth (y', m') then (y', m', d)
      else addMonths (y', m', d) k
    end

  fun addYears ymd k = addMonths ymd (12 * k)

  fun allDigits s = s <> "" andalso CharVector.all Char.isDigit s

  (* Parse a positive decimal rule part via IntInf so a large untrusted value
     never raises Overflow (Int.fromString does past 2^31 on 32-bit MLton, but
     not on 63-bit Poly/ML — a crash and a cross-compiler divergence). Returns
     NONE past 2^31-1; anything but digits, and zero, raises Fail. *)
  fun positive name s =
    case (if allDigits s then IntInf.fromString s else NONE) of
        SOME n => if n <= 0 then raise Fail (name ^ " must be positive")
                  else if n <= 2147483647 then SOME (IntInf.toInt n) else NONE
      | NONE => raise Fail ("bad " ^ name ^ ": " ^ s)

  (* Parse the leading "YYYYMMDD" of the DTSTART or UNTIL value `s`; keep the remainder
     (e.g. "T120000Z") so it can be re-attached unchanged. *)
  fun splitDate name s =
    if String.size s < 8 then raise Fail (name ^ " too short")
    else if not (allDigits (String.substring (s, 0, 8)))
    then raise Fail ("bad " ^ name ^ " digits")
    else
      let
        fun n a b = Option.valOf (Int.fromString (String.substring (s, a, b)))
        val y = n 0 4 and m = n 4 2 and d = n 6 2
        val suffix = String.extract (s, 8, NONE)
      in
        if m < 1 orelse m > 12 orelse d < 1 orelse d > daysInMonth (y, m)
        then raise Fail ("bad " ^ name ^ " date")
        else ((y, m, d), suffix)
      end

  fun pad2 n = if n < 10 then "0" ^ Int.toString n else Int.toString n
  fun pad4 n =
    let val s = Int.toString n in
      if n < 10 then "000" ^ s else if n < 100 then "00" ^ s
      else if n < 1000 then "0" ^ s else s
    end

  fun fmt ((y, m, d), suffix) = pad4 y ^ pad2 m ^ pad2 d ^ suffix

  (* Day of the week as an RRULE names it (Sakamoto's method). *)
  fun weekday (y, m, d) =
    let
      val offset = List.nth ([0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4], m - 1)
      val y = if m < 3 then y - 1 else y
      val k = (y + y div 4 - y div 100 + y div 400 + offset + d) mod 7
    in List.nth (["SU", "MO", "TU", "WE", "TH", "FR", "SA"], k) end

  (* BY* parts are not evaluated, so only those that repeat what DTSTART
     already fixes for this FREQ are accepted. YEARLY with BYMONTHDAY but no
     BYMONTH means that day of every month. *)
  fun checkByParts freq (ymd as (_, m, d)) r =
    let
      fun is v s = allDigits s andalso String.size s <= 2
                   andalso Int.fromString s = SOME v
      fun redundant (name, value) =
        case (freq, name) of
            ("WEEKLY", "BYDAY") => value = weekday ymd
          | ("MONTHLY", "BYMONTHDAY") => is d value
          | ("YEARLY", "BYMONTH") => is m value
          | ("YEARLY", "BYMONTHDAY") =>
              is d value andalso Option.isSome (rruleParam r "BYMONTH")
          | _ => false
      fun check p =
        if not (String.isPrefix "BY" p) then ()
        else
          let
            val (name, rest) = Substring.splitl (fn c => c <> #"=") (Substring.full p)
          in
            if redundant (Substring.string name,
                          Substring.string (Substring.triml 1 rest))
            then () else raise Fail ("unsupported RRULE part: " ^ p)
          end
    in List.app check (String.tokens (fn c => c = #";") r) end

  (* Is an occurrence at or before UNTIL?  Times are compared only when both
     values have one, and as written: no time zone conversion. *)
  fun notAfter (ymd, suffix) (untilYmd, untilSuffix) =
    let
      fun time s =
        if String.size s >= 7 andalso Char.toUpper (String.sub (s, 0)) = #"T"
        then SOME (String.substring (s, 1, 6)) else NONE
      fun day (y, m, d) = (y * 100 + m) * 100 + d
    in
      case Int.compare (day ymd, day untilYmd) of
          LESS => true
        | GREATER => false
        | EQUAL =>
            (case (time suffix, time untilSuffix) of
                 (SOME t, SOME u) => t <= u
               | _ => true)
    end

  (* Expand the n occurrences of an event's recurrence rule, returning the
     DTSTART value of each occurrence.  Supports FREQ = DAILY | WEEKLY |
     MONTHLY | YEARLY with an optional INTERVAL (default 1), COUNT and UNTIL.
     Occurrence 0 is DTSTART itself.  With no RRULE, only the single DTSTART
     is returned. *)
  fun expandRRuleCount ({ dtstart, rrule, ... } : vevent) n =
    let
      val (ymd0, suffix) = splitDate "DTSTART" dtstart
    in
      case rrule of
          NONE => [fmt (ymd0, suffix)]
        | SOME rule =>
            let
              val r = upper rule
              val freq =
                case rruleParam r "FREQ" of
                    SOME f => f
                  | NONE => raise Fail "RRULE has no FREQ"
              val () = checkByParts freq ymd0 r
              val interval =
                case rruleParam r "INTERVAL" of
                    (* a value past 2^31-1 steps past year 9999 as surely as
                       2^31-1 does *)
                    SOME s => Option.getOpt (positive "INTERVAL" s, 2147483647)
                  | NONE => 1
              val limit =
                case rruleParam r "COUNT" of
                    SOME s => (case positive "COUNT" s of
                                   SOME c => Int.min (n, c) | NONE => n)
                  | NONE => n
              val until = Option.map (splitDate "UNTIL") (rruleParam r "UNTIL")
              (* Dates have 4-digit years, so a step of `most` or more units
                 always leaves the range; ruling it out first keeps the date
                 arithmetic small on every compiler. *)
              fun step most add ymd =
                if interval >= most then NONE
                else
                  let val next as (y, _, _) = add ymd
                  in if y > 9999 then NONE else SOME next end
              val stepFn =
                case freq of
                    "DAILY"   => step 3660000 (fn ymd => addDays ymd interval)
                  | "WEEKLY"  => step 523000 (fn ymd => addDays ymd (7 * interval))
                  | "MONTHLY" => step 120000 (fn ymd => addMonths ymd interval)
                  | "YEARLY"  => step 10000 (fn ymd => addYears ymd interval)
                  | _ => raise Fail ("unsupported FREQ: " ^ freq)
              fun gen (k, ymd, acc) =
                if not (Option.getOpt
                          (Option.map (notAfter (ymd, suffix)) until, true))
                then List.rev acc
                else
                  let val acc = fmt (ymd, suffix) :: acc
                  in
                    if k <= 1 then List.rev acc
                    else
                      case stepFn ymd of
                          SOME next => gen (k - 1, next, acc)
                        | NONE =>
                            (* past year 9999, so also past any UNTIL *)
                            if Option.isSome until then List.rev acc
                            else raise Fail "occurrence past year 9999"
                  end
            in
              if n <= 0 then [] else gen (limit, ymd0, [])
            end
    end
end
