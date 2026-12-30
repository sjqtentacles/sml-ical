(* tzdb.sig — IANA timezone offsets from compiled rules. *)

signature TZDB =
sig
  type zone = string
  type instant = { year : int, month : int, day : int, hour : int, minute : int }

  val offsetMinutes : zone -> instant -> int
  val utcOffset     : zone -> instant -> string   (* e.g. "-0500", "+0530" *)
  val isDst         : zone -> instant -> bool
  val abbreviation  : zone -> instant -> string    (* EST/EDT, GMT/BST, CET/CEST, ... *)
  val listZones     : unit -> zone list
  val knownZone     : zone -> bool

  (* The first year from which the answers above follow the zone's real
     history. Earlier instants still get an answer, by extending the oldest
     rule backwards, but it may be wrong. NONE when there is no such bound
     (UTC, and unknown zones, which are treated as UTC). *)
  val validFrom     : zone -> int option
end
