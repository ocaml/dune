open Import

let parallelism ~build_duration ~action_duration =
  match
    match Time.Span.compare build_duration Time.Span.zero with
    | Eq | Lt -> None
    | Gt ->
      (try
         Some (Time.Span.to_secs action_duration /. Time.Span.to_secs build_duration)
       with
       | _ -> None)
  with
  | None -> ""
  | Some s -> sprintf "%.1fx" s
;;

let format ~build_duration ~action_duration =
  let duration = Time.Span.to_secs build_duration in
  match parallelism ~build_duration ~action_duration with
  | "" -> sprintf "[%.1fs]" duration
  | parallelism -> sprintf "[%.1fs] [%s]" duration parallelism
;;

let format_now started_at =
  format
    ~build_duration:(Time.diff (Time.now ()) started_at)
    ~action_duration:(Metrics.Build.action_duration ())
;;
