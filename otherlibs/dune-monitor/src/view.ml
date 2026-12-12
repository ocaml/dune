open Import
open Lwd_syntax

let divider_attr = A.(fg red)
let helper_attr = A.(fg yellow)
let user_feedback_attr = A.(fg cyan)
let active_tab_attr = A.(st bold ++ bg blue ++ fg lightwhite)
let inactive_tab_attr = A.(fg white)
let dim_attr = A.(fg lightblack)
let error_attr = A.(st bold ++ fg red)
let ok_attr = A.(fg green)

let watch_mode_label = function
  | `Eager -> "watch:eager"
  | `Passive -> "watch:passive"
  | `None -> "batch"
;;

let format_rss_mb maxrss =
  let mb =
    match Platform.OS.value with
    | Darwin -> float_of_int maxrss /. (1024.0 *. 1024.0)
    | _ -> float_of_int maxrss /. 1024.0
  in
  Printf.sprintf "%.1fMB" mb
;;

let scroll_keyboard_handler (sb : Scrollbox.t) : Ui.key -> Ui.may_handle = function
  | (`Arrow `Down | `ASCII 'j'), _ ->
    sb.vscroll ~dir:`Down;
    `Handled
  | (`Arrow `Up | `ASCII 'k'), _ ->
    sb.vscroll ~dir:`Up;
    `Handled
  | `Page `Down, _ ->
    sb.vscroll_page ~dir:`Down;
    `Handled
  | `Page `Up, _ ->
    sb.vscroll_page ~dir:`Up;
    `Handled
  | (`Home | `ASCII 'g'), _ ->
    sb.scroll_top ();
    `Handled
  | (`End | `ASCII 'G'), _ ->
    sb.scroll_bottom ();
    `Handled
  | (`Arrow `Left | `ASCII 'h'), _ ->
    sb.hscroll ~dir:`Left;
    `Handled
  | (`Arrow `Right | `ASCII 'l'), _ ->
    sb.hscroll ~dir:`Right;
    `Handled
  | _ -> `Unhandled
;;

let step_selection ~equal ~dir items current =
  match items with
  | [] -> None
  | first :: _ ->
    let arr = Array.of_list items in
    let n = Array.length arr in
    (match current with
     | None ->
       (match dir with
        | `Next -> Some first
        | `Prev -> Some arr.(n - 1))
     | Some cur ->
       let rec find i =
         if i >= n then None else if equal arr.(i) cur then Some i else find (i + 1)
       in
       (match find 0 with
        | None -> Some first
        | Some idx ->
          let next_idx =
            match dir with
            | `Next -> (idx + 1) mod n
            | `Prev -> (idx - 1 + n) mod n
          in
          Some arr.(next_idx)))
;;

let append_uchar text uchar =
  let buffer = Buffer.create (String.length text + 4) in
  Buffer.add_string buffer text;
  Buffer.add_utf_8_uchar buffer uchar;
  Buffer.contents buffer
;;

let backspace_utf_8 text =
  let len = String.length text in
  if len = 0
  then text
  else (
    let rec start pos =
      if pos > 0 && Char.code text.[pos] land 0xc0 = 0x80 then start (pos - 1) else pos
    in
    String.sub text ~pos:0 ~len:(start (len - 1)))
;;

module Filter_bar = struct
  type state =
    | Inactive
    | Editing of string
    | Active of string

  let create () = Lwd.var Inactive
  let state t = Lwd.get t

  let query = function
    | Inactive -> ""
    | Editing q | Active q -> q
  ;;

  let contains_ci ~needle haystack =
    let nlen = String.length needle in
    if nlen = 0
    then true
    else (
      let hlen = String.length haystack in
      if nlen > hlen
      then false
      else (
        let needle = String.lowercase_ascii needle in
        let haystack = String.lowercase_ascii haystack in
        let rec loop i =
          if i + nlen > hlen
          then false
          else if String.equal (String.sub haystack ~pos:i ~len:nlen) needle
          then true
          else loop (i + 1)
        in
        loop 0))
  ;;

  let handle_key t (key : Ui.key) : Ui.may_handle =
    match Lwd.peek t with
    | Editing q ->
      (match key with
       | `Escape, _ -> Lwd.set t Inactive
       | `Enter, _ -> Lwd.set t (if String.is_empty q then Inactive else Active q)
       | `Backspace, _ -> Lwd.set t (Editing (backspace_utf_8 q))
       | `ASCII 'u', [ `Ctrl ] -> Lwd.set t (Editing "")
       | `ASCII c, [] when Char.code c >= 32 && Char.code c <= 126 ->
         Lwd.set t (Editing (q ^ String.make 1 c))
       | `Uchar uchar, [] -> Lwd.set t (Editing (append_uchar q uchar))
       | _ -> ());
      `Handled
    | Inactive ->
      (match key with
       | `ASCII '/', [] ->
         Lwd.set t (Editing "");
         `Handled
       | _ -> `Unhandled)
    | Active q ->
      (match key with
       | `ASCII '/', [] ->
         Lwd.set t (Editing q);
         `Handled
       | `Escape, _ ->
         Lwd.set t Inactive;
         `Handled
       | _ -> `Unhandled)
  ;;

  let banner_with_width ~width state =
    let render q cursor hint =
      let label = I.string helper_attr "Filter: " in
      let input = I.hcat [ I.string user_feedback_attr q; cursor ] in
      let input =
        if I.width label + I.width input <= width
        then I.hcat [ label; input ]
        else I.hcrop (max 0 (I.width input - width)) 0 input
      in
      Some (Ui.atom (I.hcat [ input; I.string dim_attr hint ]))
    in
    match state with
    | Inactive -> None
    | Editing q -> render q (I.string active_tab_attr "_") "  (Enter apply, Esc clear)"
    | Active q -> render q I.empty "  ('/' edit, Esc clear)"
  ;;

  let banner = banner_with_width ~width:max_int
end

module Diagnostics_view = struct
  module Diagnostic = Dune_rpc.Private.Diagnostic
  module Diagnostic_id = Monitor_state.Diagnostic_id

  module Collapse_state = struct
    type t =
      { default_hidden : bool
      ; overrides : Diagnostic_id.Set.t
      }

    let empty = { default_hidden = false; overrides = Diagnostic_id.Set.empty }

    let is_hidden t id =
      if Diagnostic_id.Set.mem t.overrides id
      then not t.default_hidden
      else t.default_hidden
    ;;

    let toggle_one t id =
      let overrides =
        if Diagnostic_id.Set.mem t.overrides id
        then Diagnostic_id.Set.remove t.overrides id
        else Diagnostic_id.Set.add t.overrides id
      in
      { t with overrides }
    ;;

    let expand_one t id = if is_hidden t id then toggle_one t id else t

    let toggle_all t =
      { default_hidden = not t.default_hidden; overrides = Diagnostic_id.Set.empty }
    ;;

    let prune t active_ids =
      if Diagnostic_id.Set.is_empty t.overrides
      then t
      else { t with overrides = Diagnostic_id.Set.inter t.overrides active_ids }
    ;;
  end

  let synopsis_of_image ~attr ~t_width message =
    let cropped_image = I.vcrop 0 (max 0 (I.height message - 1)) message in
    let max_width = max 4 (t_width - 12) in
    let img_width = I.width cropped_image in
    if img_width > max_width
    then (
      let ellipsis = I.string attr "..." in
      let trimmed =
        I.hcrop 0 (img_width - max 0 (max_width - I.width ellipsis)) cropped_image
      in
      I.(trimmed <|> ellipsis </> I.char A.empty ' ' max_width 1))
    else I.(cropped_image </> I.char A.empty ' ' img_width 1)
  ;;

  let is_warning (diag : Diagnostic.t) =
    match diag.severity with
    | Some Warning -> true
    | Some Error | None -> false
  ;;

  let diagnostic_search_text (diag : Diagnostic.t) =
    let text = Drawing.pp_to_plain_string ~margin:max_int (Drawing.diagnostic_pp diag) in
    match diag.loc with
    | None -> text
    | Some (loc : Lexbuf.Loc.t) -> text ^ " " ^ loc.start.pos_fname
  ;;

  let is_file_promoted ~workspace_root promoted in_source =
    String.Set.mem promoted in_source
    ||
    match workspace_root with
    | Some root ->
      String.Set.exists promoted ~f:(fun dst ->
        Filename.is_relative dst
        && String.equal
             (Path.External.to_string (Path.External.relative root dst))
             in_source)
    | None ->
      String.Set.exists promoted ~f:(fun dst ->
        String.ends_with ~suffix:("/" ^ dst) in_source)
  ;;

  let make ~state ~term_size =
    let collapse = ref Collapse_state.empty in
    let collapse_version = Lwd.var 0 in
    let update_collapse f =
      collapse := f !collapse;
      Lwd.set collapse_version (Lwd.peek collapse_version + 1)
    in
    let hide_warnings = Lwd.var false in
    let filter = Filter_bar.create () in
    let selected_id = Lwd.var None in
    let diff_preview = Lwd.var (None : (Diagnostic.t * I.t) option) in
    let visible_diags_ref = ref [] in
    let diag_y_offsets = ref Diagnostic_id.Map.empty in
    let render_cache = ref Diagnostic_id.Map.empty in
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let message_images =
      let+ diags = Monitor_state.diagnostics state
      and+ hide_warn = Lwd.get hide_warnings
      and+ filter_state = Filter_bar.state filter
      and+ { Drawing.Size.width = w; _ } = term_size in
      let active_ids =
        List.fold_left
          diags
          ~init:Diagnostic_id.Set.empty
          ~f:(fun acc (d : Diagnostic.t) -> Diagnostic_id.Set.add acc d.id)
      in
      collapse := Collapse_state.prune !collapse active_ids;
      let after_warn =
        if hide_warn then List.filter diags ~f:(fun d -> not (is_warning d)) else diags
      in
      let hidden_warnings = List.length diags - List.length after_warn in
      let query = Filter_bar.query filter_state in
      let filtered =
        if String.is_empty query
        then after_warn
        else
          List.filter after_warn ~f:(fun d ->
            Filter_bar.contains_ci ~needle:query (diagnostic_search_text d))
      in
      visible_diags_ref := filtered;
      let w = max 20 (w - 1) in
      let old_cache = !render_cache in
      let new_cache, rendered =
        List.fold_left
          filtered
          ~init:(Diagnostic_id.Map.empty, [])
          ~f:(fun (cache_acc, list_acc) (diag : Diagnostic.t) ->
            let img =
              match Diagnostic_id.Map.find old_cache diag.id with
              | Some (cached_w, cached_diag, cached_img)
                when cached_w = w && Stdlib.( == ) cached_diag diag -> cached_img
              | _ -> Drawing.pp_to_image ~w (Drawing.diagnostic_pp diag)
            in
            let cache_acc = Diagnostic_id.Map.set cache_acc diag.id (w, diag, img) in
            cache_acc, (diag, img) :: list_acc)
      in
      render_cache := new_cache;
      List.rev rendered, hidden_warnings, query
    in
    let image =
      let+ messages, hidden_warnings, query = message_images
      and+ _ = Lwd.get collapse_version
      and+ selected = Lwd.get selected_id
      and+ diff_state = Lwd.get diff_preview
      and+ promoted = Monitor_state.promoted_files state
      and+ workspace_root = Monitor_state.workspace_root state
      and+ { Drawing.Size.width = t_width; _ } = term_size in
      let collapse_state = !collapse in
      match messages with
      | [] ->
        diag_y_offsets := Diagnostic_id.Map.empty;
        let msg =
          if not (String.is_empty query)
          then
            Printf.sprintf "No diagnostics matching filter %S (press Esc to clear)." query
          else if hidden_warnings > 0
          then
            Printf.sprintf
              "No errors (%d warning%s hidden; press 'w' to show)."
              hidden_warnings
              (if hidden_warnings = 1 then "" else "s")
          else "No diagnostics."
        in
        Ui.atom (I.string dim_attr msg)
      | messages ->
        let total = List.length messages in
        let max_w =
          List.fold_left
            messages
            ~init:(max 1 (t_width - 1))
            ~f:(fun acc (_, img) -> max acc (I.width img))
        in
        let _, offsets, rendered_rev =
          List.fold_left
            messages
            ~init:(0, Diagnostic_id.Map.empty, [])
            ~f:(fun (y, offsets, acc) ((diag : Diagnostic.t), msg) ->
              let index = List.length acc in
              let id = diag.id in
              let is_hidden = Collapse_state.is_hidden collapse_state id in
              let is_selected =
                match selected with
                | Some sel -> Diagnostic_id.equal sel id
                | None -> false
              in
              let cursor =
                if is_selected then I.string active_tab_attr ">" else I.empty
              in
              let status =
                I.hcat
                  [ I.uchar divider_attr (Uchar.of_char '[') 1 1
                  ; I.string user_feedback_attr (string_of_int (index + 1))
                  ; I.string divider_attr "/"
                  ; I.string user_feedback_attr (string_of_int total)
                  ; I.uchar divider_attr (Uchar.of_char ']') 1 1
                  ]
              in
              let severity_badge =
                match diag.severity with
                | Some Warning -> I.string helper_attr "[WARN]"
                | Some Error | None -> I.empty
              in
              let promo_badge =
                match diag.promotion with
                | [] -> I.empty
                | promos ->
                  let all_promoted =
                    List.for_all
                      promos
                      ~f:(fun (p : Dune_rpc.Private.Diagnostic.Promotion.t) ->
                        is_file_promoted ~workspace_root promoted p.in_source)
                  in
                  if all_promoted
                  then I.string ok_attr "[PROMOTED]"
                  else I.string user_feedback_attr "[PROMOTABLE]"
              in
              let toggle_indicator =
                I.hcat
                  [ I.uchar divider_attr (Uchar.of_char '[') 1 1
                  ; I.string helper_attr (if is_hidden then "+" else "-")
                  ; I.uchar divider_attr (Uchar.of_char ']') 1 1
                  ]
              in
              let synopsis =
                if is_hidden
                then
                  I.hcat
                    [ I.hpad 1 0 @@ I.uchar divider_attr (Uchar.of_char '[') 1 1
                    ; synopsis_of_image ~attr:helper_attr ~t_width msg
                    ; I.uchar divider_attr (Uchar.of_char ']') 1 1
                    ]
                else I.empty
              in
              let toggle_start = if is_selected then 1 else 0 in
              let mouse_handler ~x ~y = function
                | `Left when toggle_start <= x && x < toggle_start + 3 && y = 0 ->
                  update_collapse (fun c -> Collapse_state.toggle_one c id);
                  `Handled
                | `Left when y = 0 ->
                  Lwd.set selected_id (Some id);
                  `Handled
                | _ -> `Unhandled
              in
              let header =
                Ui.atom
                @@ I.zcat
                     I.
                       [ I.hsnap
                           ~align:`Left
                           max_w
                           (cursor
                            <|> toggle_indicator
                            <|> status
                            <|> severity_badge
                            <|> promo_badge
                            <|> synopsis)
                       ; Drawing.horizontal_rule ~w:max_w ~attr:divider_attr
                       ]
                |> Ui.mouse_area mouse_handler
              in
              let node =
                if is_hidden
                then header
                else (
                  match diff_state with
                  | Some (diff_diag, diff_img) when Stdlib.( == ) diff_diag diag ->
                    Ui.vcat [ header; Ui.atom msg; Ui.atom diff_img ]
                  | _ -> Ui.vcat [ header; Ui.atom msg ])
              in
              let offsets = Diagnostic_id.Map.set offsets id y in
              y + Ui.layout_height node, offsets, node :: acc)
        in
        diag_y_offsets := offsets;
        let rendered = List.rev rendered_rev in
        Ui.vcat
          (rendered @ [ Ui.atom @@ Drawing.horizontal_rule ~w:max_w ~attr:helper_attr ])
    in
    let selected () =
      match Lwd.peek selected_id with
      | None -> None
      | Some id ->
        let in_visible =
          List.exists !visible_diags_ref ~f:(fun (d : Diagnostic.t) ->
            Diagnostic_id.equal d.id id)
        in
        if not in_visible
        then None
        else
          List.find
            (Monitor_state.current_diagnostics state)
            ~f:(fun (d : Diagnostic.t) -> Diagnostic_id.equal d.id id)
    in
    let+ filter_state = Filter_bar.state filter
    and+ sb = Scrollbox.make scrollbox_state image in
    let keyboard_handler key =
      match Filter_bar.handle_key filter key with
      | `Handled -> `Handled
      | `Unhandled ->
        (match key with
         | `ASCII 'm', _ ->
           update_collapse Collapse_state.toggle_all;
           `Handled
         | `ASCII 'w', _ ->
           Lwd.set hide_warnings (not (Lwd.peek hide_warnings));
           `Handled
         | `ASCII (('n' | 'N') as c), _ ->
           let dir = if Char.equal c 'n' then `Next else `Prev in
           let visible =
             List.map !visible_diags_ref ~f:(fun (d : Diagnostic.t) -> d.id)
           in
           let next =
             step_selection ~equal:Diagnostic_id.equal ~dir visible (Lwd.peek selected_id)
           in
           Lwd.set selected_id next;
           Option.iter next ~f:(fun id ->
             Option.iter (Diagnostic_id.Map.find !diag_y_offsets id) ~f:(fun y ->
               sb.scroll_to ~y));
           `Handled
         | `ASCII 'd', _ ->
           (match selected () with
            | None -> `Unhandled
            | Some diag ->
              (match Lwd.peek diff_preview with
               | Some (cur_diag, _) when Stdlib.( == ) cur_diag diag ->
                 Lwd.set diff_preview None;
                 `Handled
               | _ ->
                 (match diag.promotion with
                  | [] -> `Handled
                  | promos ->
                    let diff_img =
                      List.map promos ~f:(fun p ->
                        Promo_diff.of_promotion p |> Promo_diff.render)
                      |> I.vcat
                    in
                    Lwd.set diff_preview (Some (diag, diff_img));
                    if Collapse_state.is_hidden !collapse diag.id
                    then update_collapse (fun c -> Collapse_state.expand_one c diag.id);
                    `Handled)))
         | (`ASCII 'o' | `ASCII 'e'), _ ->
           (match selected () with
            | None ->
              Monitor_state.set_toast
                state
                (Some
                   { Monitor_state.Toast.kind = Error
                   ; message = "Select a diagnostic with 'n' first to open in editor."
                   })
            | Some diag ->
              (match diag.loc with
               | None ->
                 Monitor_state.set_toast
                   state
                   (Some
                      { Monitor_state.Toast.kind = Error
                      ; message = "Selected diagnostic has no source location."
                      })
               | Some loc -> Monitor_state.request_open_loc state loc));
           `Handled
         | `ASCII 'p', _ ->
           (match selected () with
            | None ->
              Monitor_state.set_toast
                state
                (Some
                   { Monitor_state.Toast.kind = Error
                   ; message =
                       "Select a diagnostic with 'n' first, or press 'P' to promote all."
                   })
            | Some diag ->
              let files =
                List.map
                  diag.promotion
                  ~f:(fun (p : Dune_rpc.Private.Diagnostic.Promotion.t) -> p.in_source)
              in
              Monitor_state.enqueue_action state (Promote_files files));
           `Handled
         | `Enter, _ ->
           (match selected () with
            | None -> `Unhandled
            | Some diag ->
              update_collapse (fun c -> Collapse_state.toggle_one c diag.id);
              `Handled)
         | key -> scroll_keyboard_handler sb key)
    in
    let body =
      match Filter_bar.banner filter_state with
      | None -> sb.ui
      | Some bar -> Ui.vcat [ bar; sb.ui ]
    in
    body |> Ui.keyboard_area keyboard_handler
  ;;
end

module Jobs_view = struct
  let pp_to_single_line pp =
    let s = Format.asprintf "%a" Pp.to_fmt pp in
    String.map s ~f:(function
      | '\n' | '\r' | '\t' -> ' '
      | c -> c)
    |> String.trim
    |> Drawing.sanitize_string
  ;;

  let format_active_meta (proc : Monitor_state.Active_process.t) =
    let parts =
      List.filter_opt
        [ (match proc.target_files with
           | [] -> None
           | [ t ] -> Some (Printf.sprintf "target=%s" t)
           | t :: rest -> Some (Printf.sprintf "target=%s (+%d)" t (List.length rest)))
        ; Option.bind proc.job_slots ~f:(fun s ->
            if s > 1 then Some (Printf.sprintf "slots=%d" s) else None)
        ; Option.bind proc.queued ~f:(fun q ->
            if Time.Span.to_ns q >= 1_000_000
            then Some (Printf.sprintf "queued=%s" (Trace_event.format_span q))
            else None)
        ; (match proc.categories with
           | [] -> None
           | cats -> Some (String.concat ~sep:"," cats))
        ]
    in
    match parts with
    | [] -> ""
    | ps -> " [" ^ Drawing.sanitize_string (String.concat ~sep:" | " ps) ^ "]"
  ;;

  let render_output_preview ~prefix text =
    let lines = String.split_lines text in
    let shown, truncated =
      match List.truncate ~max_length:6 lines with
      | `Truncated xs -> xs, true
      | `Not_truncated xs -> xs, false
    in
    let header = I.string dim_attr ("    " ^ prefix ^ ":") in
    let body =
      List.map shown ~f:(fun l ->
        I.string dim_attr ("      " ^ Drawing.sanitize_string l))
    in
    let trailer = if truncated then [ I.string dim_attr "      ..." ] else [] in
    header :: (body @ trailer)
  ;;

  let render_slow_detail (a : Monitor_state.Slow_action.t) =
    let lines = ref [] in
    let add line =
      lines := I.string dim_attr ("    " ^ Drawing.sanitize_string line) :: !lines
    in
    let out, err =
      match a.kind with
      | Sandbox ->
        Option.iter a.dir ~f:(fun dir -> add ("Dir: " ^ dir));
        add "Categories: sandbox";
        [], []
      | Process
          { command
          ; target_files
          ; categories
          ; status
          ; stdout
          ; stderr
          ; cpu = _
          ; maxrss = _
          } ->
        add ("Command: " ^ command);
        Option.iter a.dir ~f:(fun dir -> add ("Dir: " ^ dir));
        (match target_files with
         | [] -> ()
         | ts -> add ("Targets: " ^ String.concat ~sep:", " ts));
        (match categories with
         | [] -> ()
         | cats -> add ("Categories: " ^ String.concat ~sep:", " cats));
        (match status with
         | Ok -> add "Status: exit 0"
         | Exit_code code -> add (Printf.sprintf "Status: exit %d" code)
         | Error err -> add ("Status: " ^ err));
        let out =
          match stdout with
          | Some s when not (String.is_empty s) ->
            render_output_preview ~prefix:"Stdout" s
          | _ -> []
        in
        let err =
          match stderr with
          | Some s when not (String.is_empty s) ->
            render_output_preview ~prefix:"Stderr" s
          | _ -> []
        in
        out, err
    in
    let base = List.rev !lines in
    match base @ out @ err with
    | [] -> [ I.string dim_attr "    No additional action details." ]
    | all -> all
  ;;

  let make ~state ~term_size =
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let selected_id = Lwd.var None in
    let expanded_id = Lwd.var None in
    let latest_ids = ref [] in
    let info_header =
      let+ jobs = Monitor_state.jobs state
      and+ server_info = Monitor_state.server_info state
      and+ concurrency = Monitor_state.concurrency state
      and+ { Drawing.Size.width = w; _ } = term_size in
      match server_info, concurrency with
      | Some info, concurrency ->
        let j = Option.value concurrency ~default:info.concurrency in
        let count_str = Printf.sprintf "Running jobs (%d/%d)" (List.length jobs) j in
        let mode_badge = Printf.sprintf "[%s]" (watch_mode_label info.watch_mode) in
        let hint =
          match concurrency with
          | Some _ -> [ I.string dim_attr "  (+/- jobs)" ]
          | None -> []
        in
        let line =
          I.hcat
            ([ I.string helper_attr count_str
             ; I.string A.empty "  "
             ; I.string user_feedback_attr mode_badge
             ]
             @ hint)
        in
        Some
          (Ui.atom (I.vcat [ line; Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 w) ]))
      | None, Some concurrency ->
        let line =
          Printf.sprintf "Jobs: %d / -j %d  (+/- jobs)" (List.length jobs) concurrency
        in
        Some
          (Ui.atom
             (I.vcat
                [ I.string helper_attr line
                ; Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 w)
                ]))
      | None, None -> None
    in
    let content =
      let+ jobs = Monitor_state.jobs state
      and+ active_procs = Monitor_state.active_processes state
      and+ slowest = Monitor_state.slowest_actions state
      and+ now = Monitor_state.now state
      and+ selected = Lwd.get selected_id
      and+ expanded = Lwd.get expanded_id
      and+ { Drawing.Size.width = w; _ } = term_size in
      latest_ids := List.map slowest ~f:(fun (a : Monitor_state.Slow_action.t) -> a.id);
      let rule = Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 (w - 1)) in
      let live_lines =
        match jobs with
        | [] -> [ I.string dim_attr "No running jobs." ]
        | jobs ->
          let jobs =
            List.sort jobs ~compare:(fun a b ->
              Float.compare
                (Dune_rpc.Private.Job.started_at a)
                (Dune_rpc.Private.Job.started_at b))
          in
          let header =
            I.string
              A.(st bold ++ fg yellow)
              (Printf.sprintf "%-8s %-9s %s" "PID" "ELAPSED" "COMMAND")
          in
          let rows =
            List.map jobs ~f:(fun job ->
              let pid = Dune_rpc.Private.Job.pid job in
              let started_at = Time.of_epoch_secs (Dune_rpc.Private.Job.started_at job) in
              let elapsed =
                Time.Span.max Time.Span.zero (Time.diff now started_at)
                |> Time.Span.to_secs
              in
              let elapsed_str = Printf.sprintf "%.1fs" elapsed in
              let desc = pp_to_single_line (Dune_rpc.Private.Job.description job) in
              let meta =
                match Int.Map.find active_procs pid with
                | None -> ""
                | Some proc -> format_active_meta proc
              in
              I.hcat
                [ I.string user_feedback_attr (Printf.sprintf "%-8d " pid)
                ; I.string ok_attr (Printf.sprintf "%-9s " elapsed_str)
                ; I.string A.empty desc
                ; I.string dim_attr meta
                ])
          in
          header :: rule :: rows
      in
      let slow_lines =
        match slowest with
        | [] -> []
        | actions ->
          let title =
            I.string
              A.(st bold ++ fg yellow)
              (Printf.sprintf
                 "%-10s %-9s %-9s %s"
                 "WALL"
                 "CPU"
                 "RSS"
                 "SLOWEST COMPLETED ACTIONS")
          in
          let rows =
            List.concat_map actions ~f:(fun (a : Monitor_state.Slow_action.t) ->
              let is_selected =
                match selected with
                | Some id -> id = a.id
                | None -> false
              in
              let is_expanded =
                match expanded with
                | Some id -> id = a.id
                | None -> false
              in
              let prefix = if is_selected then ">" else " " in
              let wall = Trace_event.format_span a.dur in
              let cpu, rss, failed =
                match a.kind with
                | Sandbox -> "-", "-", false
                | Process { cpu; maxrss; status; _ } ->
                  let cpu_str =
                    match cpu with
                    | Some span when Time.Span.to_ns span > 0 ->
                      Trace_event.format_span span
                    | _ -> "-"
                  in
                  let rss_str =
                    match maxrss with
                    | Some r when r > 0 -> format_rss_mb r
                    | _ -> "-"
                  in
                  cpu_str, rss_str, not (Trace_event.Exit_status.is_ok status)
              in
              let row_attr =
                if is_selected
                then active_tab_attr
                else if failed
                then error_attr
                else A.empty
              in
              let row =
                I.hcat
                  [ I.string
                      (if is_selected then active_tab_attr else helper_attr)
                      (Printf.sprintf "%s%-9s " prefix wall)
                  ; I.string row_attr (Printf.sprintf "%-9s " cpu)
                  ; I.string row_attr (Printf.sprintf "%-9s " rss)
                  ; I.string row_attr (Drawing.sanitize_string a.label)
                  ]
              in
              if is_expanded then row :: render_slow_detail a else [ row ])
          in
          I.void 0 1 :: title :: rule :: rows
      in
      Ui.atom (I.vcat (live_lines @ slow_lines))
    in
    let+ info_header = info_header
    and+ sb = Scrollbox.make scrollbox_state content in
    let keyboard_handler = function
      | `ASCII (('n' | 'N') as c), _ ->
        let dir = if Char.equal c 'n' then `Next else `Prev in
        Lwd.set
          selected_id
          (step_selection ~equal:Int.equal ~dir !latest_ids (Lwd.peek selected_id));
        `Handled
      | `Enter, _ ->
        let target =
          match Lwd.peek selected_id, !latest_ids with
          | Some id, _ -> Some id
          | None, first :: _ ->
            Lwd.set selected_id (Some first);
            Some first
          | None, [] -> None
        in
        (match target with
         | None -> `Unhandled
         | Some id ->
           let next =
             match Lwd.peek expanded_id with
             | Some cur when cur = id -> None
             | _ -> Some id
           in
           Lwd.set expanded_id next;
           `Handled)
      | key -> scroll_keyboard_handler sb key
    in
    let body =
      match info_header with
      | None -> sb.ui
      | Some hdr -> Ui.vcat [ hdr; sb.ui ]
    in
    body |> Ui.keyboard_area keyboard_handler
  ;;
end

module Trace_view = struct
  module Category_filter = struct
    type t =
      | All
      | Build
      | Process
      | Sandbox
      | File_watcher
      | Cache
      | Promote
      | Log

    let next = function
      | All -> Build
      | Build -> Process
      | Process -> Sandbox
      | Sandbox -> File_watcher
      | File_watcher -> Cache
      | Cache -> Promote
      | Promote -> Log
      | Log -> All
    ;;

    let label = function
      | All -> None
      | Build -> Some "build"
      | Process -> Some "process"
      | Sandbox -> Some "sandbox"
      | File_watcher -> Some "file_watcher"
      | Cache -> Some "cache"
      | Promote -> Some "promote"
      | Log -> Some "log"
    ;;

    let matches t (ev : Trace_event.t) =
      match t, ev.kind with
      | All, _ -> true
      | Build, (Build_start _ | Build_restart _ | Build_finish _) -> true
      | Process, (Process_start _ | Process_finish _) -> true
      | Sandbox, Sandbox _ -> true
      | File_watcher, File_watcher _ -> true
      | Cache, (Cache_hit _ | Cache_miss _) -> true
      | Promote, Promote _ -> true
      | Log, Log _ -> true
      | (Build | Process | Sandbox | File_watcher | Cache | Promote | Log), _ -> false
    ;;
  end

  type pause_state =
    | Live
    | Paused of
        { events : Trace_event.t list
        ; total : int
        ; generation : int
        }

  let attr_of_event (ev : Trace_event.t) =
    match ev.kind with
    | Process_finish { status; _ } when not (Trace_event.Exit_status.is_ok status) ->
      error_attr
    | Process_finish _ | Process_start _ -> user_feedback_attr
    | Sandbox _ -> helper_attr
    | Build_finish { stats = { outcome = Some Failure; _ }; _ } -> error_attr
    | Build_restart _ -> helper_attr
    | Build_start _ | Build_finish _ -> ok_attr
    | File_watcher (Warning _) -> error_attr
    | File_watcher (Event _) -> user_feedback_attr
    | Promote _ -> ok_attr
    | Log _ -> helper_attr
    | Cache_hit _ -> ok_attr
    | Cache_miss _ -> helper_attr
    | Gc _ -> A.(fg magenta)
    | Cram _ -> user_feedback_attr
    | Pkg_fetch _ -> helper_attr
    | Config_init _ -> ok_attr
    | Config_exit -> divider_attr
    | Generic _ -> A.empty
  ;;

  let make ~state ~term_size =
    let filter = Filter_bar.create () in
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let pause_state = Lwd.var Live in
    let category_filter = Lwd.var Category_filter.All in
    let latest_events = ref ([] : Trace_event.t list) in
    let latest_total = ref 0 in
    let latest_generation = ref 0 in
    let header =
      let+ summary = Monitor_state.trace_summary state
      and+ rpc_info = Monitor_state.server_info state
      and+ pstate = Lwd.get pause_state
      and+ filter = Lwd.get category_filter
      and+ { Drawing.Size.width = w; _ } = term_size in
      latest_total := summary.total_events;
      latest_generation := summary.generation;
      let pstate =
        match pstate with
        | Paused { generation; _ } when generation <> summary.generation -> Live
        | _ -> pstate
      in
      let path_str =
        Option.map summary.trace_path ~f:Path.External.to_string
        |> Option.value ~default:"<none>"
        |> Drawing.sanitize_string
      in
      let cache_str =
        match summary.cache_stats with
        | Some { hits; misses } -> Printf.sprintf "%d hits / %d misses" hits misses
        | None -> "n/a (DUNE_TRACE=+cache)"
      in
      let mem_str =
        match summary.last_heap, summary.last_maxrss with
        | Some heap, _ ->
          Printf.sprintf " | Heap: %s" (Trace_event.Byte_size.to_string heap)
        | None, Some rss when rss > 0 -> Printf.sprintf " | RSS: %s" (format_rss_mb rss)
        | None, _ -> ""
      in
      let filter_str =
        match Category_filter.label filter with
        | None -> ""
        | Some cat -> Printf.sprintf " | Filter: %s" cat
      in
      let pause_str =
        match pstate with
        | Live -> ""
        | Paused { total; _ } ->
          let buffered = max 0 (summary.total_events - total) in
          if buffered > 0
          then Printf.sprintf " | [PAUSED +%d]" buffered
          else " | [PAUSED]"
      in
      let server_str =
        match summary.server_info with
        | None -> ""
        | Some { version; pid; _ } ->
          let parts =
            List.filter_opt
              [ Option.map version ~f:(fun v -> "Dune " ^ v)
              ; Option.map pid ~f:(fun p -> Printf.sprintf "pid=%d" (Pid.to_int p))
              ]
          in
          (match parts with
           | [] -> ""
           | ps -> " | " ^ Drawing.sanitize_string (String.concat ~sep:" " ps))
      in
      let rpc_info_str =
        match rpc_info with
        | None -> ""
        | Some info ->
          Printf.sprintf " | %s -j %d" (watch_mode_label info.watch_mode) info.concurrency
      in
      let line =
        Printf.sprintf
          "Trace: %s%s%s | Events: %d | Cache: %s%s%s%s"
          path_str
          server_str
          rpc_info_str
          summary.total_events
          cache_str
          mem_str
          filter_str
          pause_str
      in
      let warn_lines =
        match summary.watcher_warning with
        | None -> []
        | Some warn ->
          [ I.string
              error_attr
              (Printf.sprintf
                 "File watcher warning (%s): watch mode may miss changes."
                 (Trace_event.Watcher_warning.to_string warn))
          ]
      in
      Ui.atom
        (I.vcat
           ((I.string helper_attr line :: warn_lines)
            @ [ Drawing.horizontal_rule ~attr:dim_attr ~w:(max 40 w) ]))
    in
    let content =
      let+ events = Monitor_state.trace_events state
      and+ summary = Monitor_state.trace_summary state
      and+ pstate = Lwd.get pause_state
      and+ cat_filter = Lwd.get category_filter
      and+ filter_state = Filter_bar.state filter in
      latest_events := events;
      let shown =
        match pstate with
        | Live -> events
        | Paused { generation; _ } when generation <> summary.generation -> events
        | Paused { events = frozen; _ } -> frozen
      in
      let by_category = List.filter shown ~f:(Category_filter.matches cat_filter) in
      let query = Filter_bar.query filter_state in
      let filtered =
        if String.is_empty query
        then by_category
        else
          List.filter by_category ~f:(fun ev ->
            Filter_bar.contains_ci ~needle:query (Trace_event.summary ev))
      in
      match filtered with
      | [] ->
        let msg =
          if not (String.is_empty query)
          then
            Printf.sprintf
              "No trace events matching filter %S (press Esc to clear)."
              query
          else (
            match Category_filter.label cat_filter with
            | None -> "Waiting for trace events..."
            | Some cat -> Printf.sprintf "No '%s' trace events." cat)
        in
        Ui.atom (I.string dim_attr msg)
      | filtered ->
        let rows =
          List.map filtered ~f:(fun ev ->
            I.string (attr_of_event ev) (Trace_event.summary ev))
        in
        Ui.atom (I.vcat rows)
    in
    let+ header = header
    and+ filter_state = Filter_bar.state filter
    and+ sb = Scrollbox.make scrollbox_state content in
    let keyboard_handler key =
      match Filter_bar.handle_key filter key with
      | `Handled -> `Handled
      | `Unhandled ->
        (match key with
         | `ASCII ' ', _ ->
           let next =
             match Lwd.peek pause_state with
             | Paused { generation; _ } when generation = !latest_generation -> Live
             | Live | Paused _ ->
               Paused
                 { events = !latest_events
                 ; total = !latest_total
                 ; generation = !latest_generation
                 }
           in
           Lwd.set pause_state next;
           `Handled
         | `ASCII 'c', _ ->
           Lwd.set category_filter (Category_filter.next (Lwd.peek category_filter));
           `Handled
         | key -> scroll_keyboard_handler sb key)
    in
    let parts =
      match Filter_bar.banner filter_state with
      | None -> [ header; sb.ui ]
      | Some bar -> [ header; bar; sb.ui ]
    in
    Ui.vcat parts |> Ui.keyboard_area keyboard_handler
  ;;
end

module Builds_view = struct
  module Round_id = Monitor_state.Build_round.Id

  let parallelism ~dur ~process_elapsed =
    match dur, process_elapsed with
    | Some d, Some p ->
      let d_ns = Time.Span.to_ns d in
      let p_ns = Time.Span.to_ns p in
      if d_ns > 0 && p_ns > 0 then Some (float_of_int p_ns /. float_of_int d_ns) else None
    | _ -> None
  ;;

  let parallelism_str ~dur ~process_elapsed =
    match parallelism ~dur ~process_elapsed with
    | Some ratio -> Printf.sprintf "%.1fx" ratio
    | None -> "-"
  ;;

  let trigger (r : Monitor_state.Build_round.t) =
    (match r.triggers with
     | first :: _ -> Some first
     | [] -> List.hd_opt r.reasons)
    |> Option.map ~f:Drawing.sanitize_string
  ;;

  let outcome_cell (r : Monitor_state.Build_round.t) =
    match r.status with
    | Running -> "running", user_feedback_attr
    | Finished f ->
      (match f.stats.outcome with
       | Some Success -> "ok", ok_attr
       | Some Failure -> "failed", error_attr
       | Some other ->
         Drawing.sanitize_string (Trace_event.Build_outcome.to_string other), helper_attr
       | None -> "done", helper_attr)
  ;;

  type column =
    | Run
    | Outcome
    | Wall
    | Procs
    | Par
    | Rules
    | Rss
    | Trigger

  type direction =
    | Asc
    | Desc

  let columns =
    [| Run, "RUN", 8
     ; Outcome, "OUTCOME", 10
     ; Wall, "WALL", 10
     ; Procs, "PROCS", 7
     ; Par, "PAR", 7
     ; Rules, "RULES(v/d/f)", 15
     ; Rss, "RSS", 12
     ; Trigger, "TRIGGER", 9
    |]
  ;;

  let toggle_sort current column =
    let direction =
      match current with
      | c, Asc when c = column -> Desc
      | c, Desc when c = column -> Asc
      | _ ->
        (match column with
         | Outcome | Trigger -> Asc
         | Run | Wall | Procs | Par | Rules | Rss -> Desc)
    in
    column, direction
  ;;

  let compare_rounds (column, direction) =
    let ordered compare a b =
      match direction with
      | Asc -> compare a b
      | Desc -> compare b a
    in
    let present_first compare a b =
      match a, b with
      | None, None -> Ordering.Eq
      | None, Some _ -> Gt
      | Some _, None -> Lt
      | Some a, Some b -> compare a b
    in
    let optional compare = present_first (ordered compare) in
    let by key compare a b = compare (key a) (key b) in
    let finished f (r : Monitor_state.Build_round.t) =
      match r.status with
      | Running -> None
      | Finished s -> f s
    in
    match column with
    | Run ->
      by
        (fun r -> r.Monitor_state.Build_round.run_id)
        (ordered Trace_event.Run_id.compare)
    | Outcome -> by (fun r -> fst (outcome_cell r)) (ordered String.compare)
    | Wall -> by (finished (fun s -> s.dur)) (optional Time.Span.compare)
    | Procs -> by (finished (fun s -> s.stats.process_count)) (optional Int.compare)
    | Par ->
      by
        (finished (fun s ->
           parallelism ~dur:s.dur ~process_elapsed:s.stats.process_elapsed))
        (optional Float.compare)
    | Rules ->
      let rules (s : Monitor_state.Build_round.finished) =
        match s.stats.validated, s.stats.failed with
        | Some v, Some f -> Some (v, s.stats.discovered, f)
        | _ -> None
      in
      let compare (v, d, f) (v', d', f') =
        match ordered Int.compare v v' with
        | Eq ->
          (match optional Int.compare d d' with
           | Eq -> ordered Int.compare f f'
           | order -> order)
        | order -> order
      in
      by (finished rules) (present_first compare)
    | Rss ->
      by
        (fun (r : Monitor_state.Build_round.t) ->
           match r.maxrss with
           | Some n when n > 0 -> Some n
           | _ -> None)
        (optional Int.compare)
    | Trigger -> by trigger (optional String.compare)
  ;;

  let render_detail (r : Monitor_state.Build_round.t) =
    let lines = ref [] in
    let add line =
      lines := I.string dim_attr ("    " ^ Drawing.sanitize_string line) :: !lines
    in
    let restart_duration =
      match r.status with
      | Running -> None
      | Finished { stats; _ } -> stats.restart_duration
    in
    (match restart_duration, r.restarts with
     | Some span, n when Time.Span.to_ns span > 0 || n > 0 ->
       add (Printf.sprintf "Restarts: %d (overhead %s)" n (Trace_event.format_span span))
     | None, n when n > 0 -> add (Printf.sprintf "Restarts: %d" n)
     | _ -> ());
    (match r.reasons with
     | [] -> ()
     | rs -> add ("Reasons: " ^ String.concat ~sep:", " rs));
    (match r.triggers with
     | [] -> ()
     | ts -> add ("Triggers: " ^ String.concat ~sep:", " ts));
    (match r.status with
     | Running -> ()
     | Finished { dur; stats } ->
       (match stats.process_count, stats.process_elapsed with
        | Some count, Some elapsed ->
          add
            (Printf.sprintf
               "Processes: %d (action time %s, parallelism %s)"
               count
               (Trace_event.format_span elapsed)
               (parallelism_str ~dur ~process_elapsed:stats.process_elapsed))
        | Some count, None -> add (Printf.sprintf "Processes: %d" count)
        | _ -> ());
       (match stats.memo_compute_nodes, stats.memo_restore_nodes with
        | Some comp, Some rest ->
          add (Printf.sprintf "Memo: %d computed, %d restored" comp rest)
        | _ -> ()));
    match List.rev !lines with
    | [] -> [ I.string dim_attr "    No additional round details." ]
    | ls -> ls
  ;;

  let make ~state ~term_size =
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let selected_run = Lwd.var None in
    let expanded_run = Lwd.var None in
    let latest_runs = ref [] in
    let sort = Lwd.var (Run, Desc) in
    let filter = Filter_bar.create () in
    let displayed =
      let+ rounds = Monitor_state.build_rounds state
      and+ sort = Lwd.get sort
      and+ filter_state = Filter_bar.state filter in
      let query = Filter_bar.query filter_state in
      let filtered =
        if String.is_empty query
        then rounds
        else
          List.filter rounds ~f:(fun (r : Monitor_state.Build_round.t) ->
            List.exists r.triggers ~f:(Filter_bar.contains_ci ~needle:query))
      in
      List.stable_sort filtered ~compare:(compare_rounds sort)
    in
    let content =
      let+ rounds = displayed
      and+ current_sort = Lwd.get sort
      and+ selected = Lwd.get selected_run
      and+ expanded = Lwd.get expanded_run
      and+ filter_state = Filter_bar.state filter
      and+ { Drawing.Size.width = w; _ } = term_size in
      latest_runs := List.map rounds ~f:(fun (r : Monitor_state.Build_round.t) -> r.id);
      let widths = Array.map columns ~f:(fun (_, _, width) -> width) in
      let rule = Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 (w - 1)) in
      let rows =
        List.map rounds ~f:(fun (r : Monitor_state.Build_round.t) ->
          let matches = function
            | Some id -> Round_id.equal id r.id
            | None -> false
          in
          let is_selected = matches selected in
          let is_expanded = matches expanded in
          let prefix = if is_selected then ">" else " " in
          let run_str =
            Printf.sprintf "%s#%d" prefix (Trace_event.Run_id.to_int r.run_id)
          in
          let outcome_str, outcome_attr = outcome_cell r in
          let wall_str, procs_str, par_str, rules_str =
            match r.status with
            | Running -> "-", "-", "-", "-"
            | Finished { dur; stats } ->
              let wall_str =
                match dur with
                | Some span -> Trace_event.format_span span
                | None -> "-"
              in
              let procs_str =
                match stats.process_count with
                | Some n -> Int.to_string n
                | None -> "-"
              in
              let par_str = parallelism_str ~dur ~process_elapsed:stats.process_elapsed in
              let rules_str =
                match stats.validated, stats.discovered, stats.failed with
                | Some v, Some d, Some fail -> Printf.sprintf "%d/%d/%d" v d fail
                | Some v, None, Some fail -> Printf.sprintf "%d/-/%d" v fail
                | _ -> "-"
              in
              wall_str, procs_str, par_str, rules_str
          in
          let rss_str =
            match r.maxrss with
            | Some rss when rss > 0 -> format_rss_mb rss
            | _ -> "-"
          in
          let trigger_str = Option.value (trigger r) ~default:"" in
          let row_attr = if is_selected then active_tab_attr else A.empty in
          let cells =
            Array.mapi columns ~f:(fun i (column, _, _) ->
              let attr, text =
                match column with
                | Run -> user_feedback_attr, run_str
                | Outcome -> outcome_attr, outcome_str
                | Wall -> row_attr, wall_str
                | Procs -> row_attr, procs_str
                | Par -> row_attr, par_str
                | Rules -> row_attr, rules_str
                | Rss -> row_attr, rss_str
                | Trigger -> row_attr, trigger_str
              in
              let image = I.string (if is_selected then active_tab_attr else attr) text in
              let gap = if column = Trigger then 0 else 1 in
              widths.(i) <- max widths.(i) (I.width image + gap);
              image)
          in
          cells, row_attr, if is_expanded then render_detail r else [])
      in
      let header =
        Array.mapi columns ~f:(fun i (column, label, _) ->
          let arrow =
            match current_sort with
            | c, Asc when c = column -> "▲"
            | c, Desc when c = column -> "▼"
            | _ -> " "
          in
          let cell =
            I.string A.(st bold ++ fg yellow) (label ^ " " ^ arrow)
            |> I.hsnap ~align:`Left widths.(i)
            |> Ui.atom
          in
          Button.of_ cell (fun () -> Lwd.set sort (toggle_sort (Lwd.peek sort) column)))
        |> Array.to_list
        |> Ui.hcat
      in
      let rows =
        match rows with
        | [] when String.is_empty (Filter_bar.query filter_state) ->
          [ I.string dim_attr "No build rounds recorded yet." ]
        | rows ->
          List.concat_map rows ~f:(fun (cells, row_attr, detail) ->
            let row =
              Array.mapi cells ~f:(fun i image ->
                I.hcat [ image; I.char row_attr ' ' (widths.(i) - I.width image) 1 ])
              |> Array.to_list
              |> I.hcat
            in
            row :: detail)
      in
      Ui.join_y header (Ui.atom (I.vcat (rule :: rows)))
    in
    let+ sb = Scrollbox.make scrollbox_state content
    and+ filter_state = Filter_bar.state filter
    and+ rounds = Monitor_state.build_rounds state
    and+ filtered = displayed
    and+ { Drawing.Size.width; _ } = term_size in
    let navigation_handler = function
      | `ASCII ('n' | 'N'), _ when List.is_empty !latest_runs -> `Handled
      | `ASCII (('n' | 'N') as c), _ ->
        let dir = if Char.equal c 'n' then `Next else `Prev in
        Lwd.set
          selected_run
          (step_selection ~equal:Round_id.equal ~dir !latest_runs (Lwd.peek selected_run));
        `Handled
      | `Enter, _ ->
        let target =
          match Lwd.peek selected_run, !latest_runs with
          | Some id, runs when List.mem runs id ~equal:Round_id.equal -> Some id
          | _, first :: _ ->
            Lwd.set selected_run (Some first);
            Some first
          | _, [] -> None
        in
        (match target with
         | None -> `Unhandled
         | Some id ->
           let next =
             match Lwd.peek expanded_run with
             | Some cur when Round_id.equal cur id -> None
             | _ -> Some id
           in
           Lwd.set expanded_run next;
           `Handled)
      | key -> scroll_keyboard_handler sb key
    in
    let keyboard_handler key =
      let before = Filter_bar.query (Lwd.peek filter) in
      match Filter_bar.handle_key filter key with
      | `Unhandled -> navigation_handler key
      | `Handled ->
        if not (String.equal before (Filter_bar.query (Lwd.peek filter)))
        then sb.scroll_top ();
        `Handled
    in
    let footer =
      match Filter_bar.banner_with_width ~width filter_state with
      | None ->
        Ui.atom
          (I.string
             dim_attr
             "/ filter trigger paths (up to 10 recorded per build, not all causes)")
      | Some bar ->
        let counts =
          Printf.sprintf
            "  %d matching / %d recorded builds"
            (List.length filtered)
            (List.length rounds)
        in
        let bar = Ui.join_x bar (Ui.atom (I.string helper_attr counts)) in
        if List.is_empty filtered && not (String.is_empty (Filter_bar.query filter_state))
        then Ui.join_y (Ui.atom (I.string dim_attr "No matching builds; Esc clear.")) bar
        else bar
    in
    Ui.join_y sb.ui footer |> Ui.keyboard_area keyboard_handler
  ;;
end

let render_progress_bar ~width fraction =
  let fraction = if fraction > 1.0 then 1.0 else Float.max 0.0 fraction in
  let eighths = int_of_float ((fraction *. float_of_int width *. 8.) +. 0.5) in
  let filled = eighths / 8 in
  let edge =
    match eighths mod 8 with
    | 0 -> I.empty
    | n ->
      (* Unicode's left blocks run from seven eighths down to one eighth. *)
      I.uchar ok_attr (Uchar.of_int (0x2590 - n)) 1 1
  in
  I.hcat
    [ I.uchar ok_attr (Uchar.of_int 0x2588) filled 1
    ; edge
    ; I.uchar dim_attr (Uchar.of_int 0x2591) (width - filled - I.width edge) 1
    ]
;;

let tab_bar ~state ~term_size =
  let+ active = Monitor_state.active_tab state
  and+ diags = Monitor_state.diagnostics state
  and+ jobs = Monitor_state.jobs state
  and+ server_info = Monitor_state.server_info state
  and+ summary = Monitor_state.trace_summary state
  and+ rounds = Monitor_state.build_rounds state
  and+ fraction = Monitor_state.progress_fraction state
  and+ { Drawing.Size.width = w; _ } = term_size in
  let make_tab idx tab count_str =
    let is_active = Monitor_state.Tab.equal active tab in
    let attr = if is_active then active_tab_attr else inactive_tab_attr in
    let text =
      Printf.sprintf " [%d] %s (%s) " idx (Monitor_state.Tab.label tab) count_str
    in
    Button.of_
      (Ui.atom (I.string attr text))
      (fun () -> Monitor_state.set_active_tab state tab)
  in
  let diag_count_str =
    let warnings =
      List.fold_left diags ~init:0 ~f:(fun acc d ->
        if Diagnostics_view.is_warning d then acc + 1 else acc)
    in
    let errors = List.length diags - warnings in
    if warnings > 0
    then Printf.sprintf "%d err, %d warn" errors warnings
    else Int.to_string (List.length diags)
  in
  let jobs_count_str =
    match server_info with
    | Some { Dune_rpc.Private.Server_info.concurrency; _ } ->
      Printf.sprintf "%d/%d" (List.length jobs) concurrency
    | None -> Int.to_string (List.length jobs)
  in
  let tabs =
    Ui.hcat
      [ make_tab 1 Diagnostics diag_count_str
      ; Ui.space 1 1
      ; make_tab 2 Jobs jobs_count_str
      ; Ui.space 1 1
      ; make_tab 3 Trace (Int.to_string summary.total_events)
      ; Ui.space 1 1
      ; make_tab 4 Builds (Int.to_string (List.length rounds))
      ]
  in
  let width = max 1 w in
  let separator =
    match fraction with
    | Some fraction -> render_progress_bar ~width fraction
    | None -> Drawing.horizontal_rule ~attr:dim_attr ~w:width
  in
  Ui.vcat [ tabs; Ui.atom separator ]
;;

let status_bar ~state ~term_size ~toggle_help =
  let help_button =
    let image =
      I.hcat
        [ I.uchar helper_attr (Uchar.of_char '[') 1 1
        ; I.char user_feedback_attr '?' 1 1
        ; I.uchar helper_attr (Uchar.of_char ']') 1 1
        ]
    in
    Button.of_ (Ui.atom image) toggle_help
  in
  let+ { Drawing.Size.width = w; _ } = term_size
  and+ pp = Monitor_state.status_pp state in
  let width = max 1 w in
  let status = Drawing.pp_to_image ~w:width (Pp.hbox pp) in
  let remaining = max 0 (w - Ui.layout_width help_button) in
  let status =
    I.hcat [ I.char helper_attr ' ' 1 1; status; I.char helper_attr ' ' 1 1 ]
    |> I.hsnap ~align:`Left remaining
    |> I.vsnap ~align:`Top 1
  in
  let rule = Drawing.horizontal_rule ~attr:helper_attr ~w:remaining in
  Ui.hcat [ help_button; Ui.atom (I.zcat [ status; rule ]) ]
;;

let toast_bar ~state ~term_size =
  let+ toast = Monitor_state.toast state
  and+ { Drawing.Size.width = w; _ } = term_size in
  match toast with
  | None -> Ui.empty
  | Some { Monitor_state.Toast.kind; message } ->
    let attr =
      match kind with
      | Info -> ok_attr
      | Error -> error_attr
    in
    let text = Drawing.sanitize_string message in
    Ui.vcat
      [ Ui.atom (I.string attr text)
      ; Ui.atom (Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 w))
      ]
;;

module Workspace_switcher = struct
  type t =
    { ui : Ui.t Lwd.t
    ; open_ : unit -> unit
    ; close : unit -> unit
    }

  let make ~state ~term_size =
    let enabled = Lwd.var false in
    let selected_idx = Lwd.var 0 in
    let focus_handle = Nottui.Focus.make () in
    let latest_workspaces = ref ([] : Workspace_registry.Instance.t list) in
    let set_enabled value =
      if value
      then (
        Lwd.set selected_idx 0;
        Nottui.Focus.request focus_handle)
      else Nottui.Focus.release focus_handle;
      Lwd.set enabled value
    in
    let open_ () =
      Monitor_state.request_workspaces_refresh state;
      set_enabled true
    in
    let close () = if Lwd.peek enabled then set_enabled false in
    let ui =
      let+ is_enabled = Lwd.get enabled
      and+ focus = Nottui.Focus.status focus_handle
      and+ workspaces = Monitor_state.workspaces state
      and+ active_root = Monitor_state.workspace_root state
      and+ sel = Lwd.get selected_idx
      and+ size = term_size in
      latest_workspaces := workspaces;
      if not is_enabled
      then Ui.empty
      else (
        let n = List.length workspaces in
        let sel = if n = 0 then 0 else max 0 (min sel (n - 1)) in
        let body_lines =
          match workspaces with
          | [] -> [ I.string dim_attr "No running Dune RPC instances found." ]
          | ws ->
            List.mapi ws ~f:(fun i (inst : Workspace_registry.Instance.t) ->
              let is_sel = i = sel in
              let is_active =
                match active_root with
                | Some root -> Path.External.equal root inst.root
                | None -> false
              in
              let prefix = if is_sel then "> " else "  " in
              let active_tag = if is_active then " [active]" else "" in
              let text =
                Printf.sprintf
                  "%s%s (pid %d)%s"
                  prefix
                  (Path.External.to_string inst.root)
                  (Pid.to_int inst.pid)
                  active_tag
                |> Drawing.sanitize_string
              in
              let attr =
                if is_sel then active_tab_attr else if is_active then ok_attr else A.empty
              in
              I.string attr text)
        in
        let footer = I.string dim_attr "j/k move, Enter switch, r refresh, Esc close" in
        let image =
          I.vcat (body_lines @ [ I.string A.empty ""; footer ])
          |> I.pad ~l:1 ~r:1 ~t:1 ~b:1
          |> Drawing.centered_box
               ~attr:divider_attr
               ~title:"Workspaces"
               ~title_attr:helper_attr
               ~size
        in
        let mouse_handler ~x:_ ~y:_ = function
          | `Left | `Middle | `Right | `Scroll _ -> `Handled
        in
        let keyboard_handler : Ui.key -> Ui.may_handle = function
          | (`Escape | `ASCII 'W' | `ASCII 'q'), _ ->
            set_enabled false;
            `Handled
          | (`Arrow `Down | `ASCII 'j'), _ ->
            let count = List.length !latest_workspaces in
            if count > 0
            then (
              let cur = max 0 (min (Lwd.peek selected_idx) (count - 1)) in
              Lwd.set selected_idx ((cur + 1) mod count));
            `Handled
          | (`Arrow `Up | `ASCII 'k'), _ ->
            let count = List.length !latest_workspaces in
            if count > 0
            then (
              let cur = max 0 (min (Lwd.peek selected_idx) (count - 1)) in
              Lwd.set selected_idx ((cur - 1 + count) mod count));
            `Handled
          | `ASCII 'r', _ ->
            Monitor_state.request_workspaces_refresh state;
            `Handled
          | `Enter, _ ->
            let ws = !latest_workspaces in
            let count = List.length ws in
            if count > 0
            then (
              let idx = max 0 (min (Lwd.peek selected_idx) (count - 1)) in
              Option.iter (List.nth ws idx) ~f:(fun inst ->
                Monitor_state.request_workspace_switch state inst));
            set_enabled false;
            `Handled
          | _ -> `Handled
        in
        Ui.atom image
        |> Ui.mouse_area mouse_handler
        |> Ui.keyboard_area ~focus keyboard_handler)
    in
    { ui; open_; close }
  ;;
end

module Shutdown_confirm = struct
  type t =
    { ui : Ui.t Lwd.t
    ; open_ : unit -> unit
    ; close : unit -> unit
    ; is_enabled : unit -> bool
    ; handle_key : Ui.key -> Ui.may_handle
    }

  let make ~state ~term_size =
    let enabled = Lwd.var false in
    let focus_handle = Nottui.Focus.make () in
    let set_enabled value =
      if value
      then Nottui.Focus.request focus_handle
      else Nottui.Focus.release focus_handle;
      Lwd.set enabled value
    in
    let open_ () =
      set_enabled true;
      Monitor_state.set_toast
        state
        (Some
           { Monitor_state.Toast.kind = Error
           ; message =
               "Press 'X' again to shut down Dune server, any other key to cancel."
           })
    in
    let close () = if Lwd.peek enabled then set_enabled false in
    let is_enabled () = Lwd.peek enabled in
    let cancel () =
      set_enabled false;
      Monitor_state.set_toast
        state
        (Some { Monitor_state.Toast.kind = Info; message = "Shutdown cancelled." })
    in
    let handle_key : Ui.key -> Ui.may_handle = function
      | `ASCII 'X', _ ->
        set_enabled false;
        Monitor_state.enqueue_action state Shutdown;
        `Handled
      | _ ->
        cancel ();
        `Handled
    in
    let ui =
      let+ is_enabled = Lwd.get enabled
      and+ focus = Nottui.Focus.status focus_handle
      and+ size = term_size in
      if not is_enabled
      then Ui.empty
      else (
        let image =
          I.vcat
            [ I.string error_attr "Press 'X' again to shut down Dune server."
            ; I.string dim_attr "Press any other key or click to cancel."
            ]
          |> I.pad ~l:1 ~r:1 ~t:1 ~b:1
          |> Drawing.centered_box
               ~attr:divider_attr
               ~title:"Confirm Shutdown"
               ~title_attr:error_attr
               ~size
        in
        let mouse_handler ~x:_ ~y:_ = function
          | `Left | `Middle | `Right | `Scroll _ ->
            cancel ();
            `Handled
        in
        Ui.atom image |> Ui.mouse_area mouse_handler |> Ui.keyboard_area ~focus handle_key)
    in
    { ui; open_; close; is_enabled; handle_key }
  ;;
end

module Server_info_modal = struct
  type t =
    { ui : Ui.t Lwd.t
    ; open_ : unit -> unit
    ; close : unit -> unit
    }

  let field_line label value =
    I.hcat
      [ I.string helper_attr (label ^ ": ")
      ; I.string A.empty (Drawing.sanitize_string value)
      ]
  ;;

  let bool_flag b = if b then "on" else "off"

  let make ~state ~term_size =
    let enabled = Lwd.var false in
    let focus_handle = Nottui.Focus.make () in
    let set_enabled value =
      if value
      then Nottui.Focus.request focus_handle
      else Nottui.Focus.release focus_handle;
      Lwd.set enabled value
    in
    let open_ () =
      Monitor_state.request_server_info_refresh state;
      set_enabled true
    in
    let close () = if Lwd.peek enabled then set_enabled false in
    let ui =
      let+ is_enabled = Lwd.get enabled
      and+ focus = Nottui.Focus.status focus_handle
      and+ server_info = Monitor_state.server_info state
      and+ summary = Monitor_state.trace_summary state
      and+ size = term_size in
      if not is_enabled
      then Ui.empty
      else (
        let trace_lines =
          match summary.server_info with
          | None -> []
          | Some { version; pid; root; _ } ->
            let dune_parts =
              List.filter_opt
                [ version
                ; Option.map pid ~f:(fun p -> Printf.sprintf "pid %d" (Pid.to_int p))
                ]
            in
            List.filter_opt
              [ (match dune_parts with
                 | [] -> None
                 | ps -> Some (field_line "Dune" (String.concat ~sep:", " ps)))
              ; Option.map root ~f:(field_line "Root")
              ]
        in
        let rpc_lines =
          match server_info with
          | None ->
            [ I.string
                dim_attr
                "Server info unavailable (not connected or unsupported by server)."
            ]
          | Some
              { Dune_rpc.Private.Server_info.watch_mode
              ; concurrency
              ; auto_promote
              ; stop_on_first_error
              ; contexts
              ; clients
              } ->
            let contexts_str =
              match contexts with
              | [] -> "none"
              | ctxs ->
                List.map
                  ctxs
                  ~f:(fun { Dune_rpc.Private.Server_info.Context.name; profile } ->
                    Printf.sprintf "%s (%s)" name profile)
                |> String.concat ~sep:", "
            in
            let flags_str =
              Printf.sprintf
                "auto-promote=%s, stop-on-first-error=%s"
                (bool_flag auto_promote)
                (bool_flag stop_on_first_error)
            in
            let client_lines =
              match clients with
              | [] -> [ field_line "Clients (0)" "none" ]
              | cs ->
                let header =
                  I.string helper_attr (Printf.sprintf "Clients (%d):" (List.length cs))
                in
                let items =
                  List.map cs ~f:(fun c ->
                    I.string user_feedback_attr ("  - " ^ Drawing.sanitize_string c))
                in
                header :: items
            in
            [ field_line "Mode" (watch_mode_label watch_mode)
            ; field_line "Concurrency" (Printf.sprintf "-j %d" concurrency)
            ; field_line "Flags" flags_str
            ; field_line "Contexts" contexts_str
            ]
            @ client_lines
        in
        let footer = I.string dim_attr "r refresh, I/Esc/q or click to close" in
        let image =
          I.vcat (trace_lines @ rpc_lines @ [ I.string A.empty ""; footer ])
          |> I.pad ~l:1 ~r:1 ~t:1 ~b:1
          |> Drawing.centered_box
               ~attr:divider_attr
               ~title:"Server Info"
               ~title_attr:helper_attr
               ~size
        in
        let mouse_handler ~x:_ ~y:_ = function
          | `Left | `Middle | `Right | `Scroll _ ->
            set_enabled false;
            `Handled
        in
        let keyboard_handler : Ui.key -> Ui.may_handle = function
          | (`Escape | `ASCII 'I' | `ASCII 'q'), _ ->
            set_enabled false;
            `Handled
          | `ASCII 'r', _ ->
            Monitor_state.request_server_info_refresh state;
            `Handled
          | _ -> `Handled
        in
        Ui.atom image
        |> Ui.mouse_area mouse_handler
        |> Ui.keyboard_area ~focus keyboard_handler)
    in
    { ui; open_; close }
  ;;
end

module Build_prompt = struct
  type t =
    { ui : Ui.t Lwd.t
    ; open_ : unit -> unit
    ; close : unit -> unit
    }

  let presets = [| "@check"; "@all"; "@runtest"; "@doc"; "@install" |]

  let render_presets ~selected =
    let items =
      Array.to_list presets
      |> List.mapi ~f:(fun i name ->
        let attr =
          match selected with
          | Some sel when sel = i -> active_tab_attr
          | _ -> user_feedback_attr
        in
        I.string attr (" " ^ name ^ " "))
    in
    I.hcat (I.string dim_attr " " :: items)
  ;;

  let make ~state ~term_size =
    let enabled = Lwd.var false in
    let input = Lwd.var "" in
    let selected_preset = Lwd.var None in
    let focus_handle = Nottui.Focus.make () in
    let set_enabled value =
      if value
      then (
        Lwd.set input "";
        Lwd.set selected_preset None;
        Nottui.Focus.request focus_handle)
      else Nottui.Focus.release focus_handle;
      Lwd.set enabled value
    in
    let open_ () = set_enabled true in
    let close () = if Lwd.peek enabled then set_enabled false in
    let select_preset idx =
      Lwd.set selected_preset (Some idx);
      Lwd.set input presets.(idx)
    in
    let ui =
      let+ is_enabled = Lwd.get enabled
      and+ focus = Nottui.Focus.status focus_handle
      and+ text = Lwd.get input
      and+ preset = Lwd.get selected_preset
      and+ size = term_size in
      if not is_enabled
      then Ui.empty
      else (
        let prompt_line =
          I.hcat
            [ I.string helper_attr "Target(s): "
            ; I.string user_feedback_attr text
            ; I.string active_tab_attr "_"
            ]
        in
        let presets_header = I.string dim_attr "Presets (Tab / Up/Down):" in
        let presets_line = render_presets ~selected:preset in
        let footer = I.string dim_attr "Enter build, Ctrl-U clear, Esc cancel" in
        let image =
          I.vcat
            [ prompt_line
            ; I.string A.empty ""
            ; presets_header
            ; presets_line
            ; I.string A.empty ""
            ; footer
            ]
          |> I.pad ~l:1 ~r:1 ~t:1 ~b:1
          |> Drawing.centered_box
               ~attr:divider_attr
               ~title:"Build Targets"
               ~title_attr:helper_attr
               ~size
        in
        let mouse_handler ~x:_ ~y:_ = function
          | `Left | `Middle | `Right | `Scroll _ -> `Handled
        in
        let keyboard_handler : Ui.key -> Ui.may_handle = function
          | `Escape, _ ->
            set_enabled false;
            `Handled
          | `Enter, _ ->
            let targets = String.extract_blank_separated_words (Lwd.peek input) in
            (match targets with
             | [] -> `Handled
             | targets ->
               set_enabled false;
               Monitor_state.enqueue_action state (Build_targets targets);
               `Handled)
          | `Backspace, _ ->
            Lwd.set input (backspace_utf_8 (Lwd.peek input));
            Lwd.set selected_preset None;
            `Handled
          | `ASCII 'u', [ `Ctrl ] ->
            Lwd.set input "";
            Lwd.set selected_preset None;
            `Handled
          | (`Tab | `Arrow `Down), _ ->
            let n = Array.length presets in
            let next =
              match Lwd.peek selected_preset with
              | None -> 0
              | Some i -> (i + 1) mod n
            in
            select_preset next;
            `Handled
          | `Arrow `Up, _ ->
            let n = Array.length presets in
            let next =
              match Lwd.peek selected_preset with
              | None -> n - 1
              | Some i -> (i - 1 + n) mod n
            in
            select_preset next;
            `Handled
          | `ASCII c, [] when Char.code c >= 32 && Char.code c <= 126 ->
            Lwd.set input (Lwd.peek input ^ String.make 1 c);
            Lwd.set selected_preset None;
            `Handled
          | `Uchar uchar, [] ->
            Lwd.set input (append_uchar (Lwd.peek input) uchar);
            Lwd.set selected_preset None;
            `Handled
          | _ -> `Handled
        in
        Ui.atom image
        |> Ui.mouse_area mouse_handler
        |> Ui.keyboard_area ~focus keyboard_handler)
    in
    { ui; open_; close }
  ;;
end

let document ~state ~term_size ~on_quit =
  let help_box =
    let help_screen_lines =
      [ "Press 'q' to quit"
      ; "Press '?' to toggle this screen"
      ; "Press 1-4 to select a pane, Tab for next, Shift-Tab for previous"
      ; "Navigate: arrows/hjkl, PgUp/PgDn, g/G or Home/End, mouse"
      ; "Diagnostics: 'n'/'N' select, Enter, 'd' diff, 'o' open, 'm'/'w'"
      ; "Filter Diagnostics/Trace/Builds: '/' search, Enter apply, Esc clear"
      ; "Trace: Space pause/resume, 'c' cycle category filter"
      ; "Jobs/Builds: 'n'/'N' select row, Enter toggle details"
      ; "Builds: click header to sort/reverse (▼ descending, ▲ ascending)"
      ; "Actions: 'b' build, 'p' promote, 'P' promote all, 'f' fmt, 't' runtest"
      ; "Concurrency: '+'/'-' adjust concurrency (-j)"
      ; "Server: 'I' info, 'W' workspaces, 'r' flush watcher, 'X' (twice) shutdown"
      ]
    in
    Help_box.make ~helper_attr ~divider_attr ~help_screen_lines ~term_size
  in
  let workspace_switcher = Workspace_switcher.make ~state ~term_size in
  let shutdown_confirm = Shutdown_confirm.make ~state ~term_size in
  let server_info_modal = Server_info_modal.make ~state ~term_size in
  let build_prompt = Build_prompt.make ~state ~term_size in
  let toggle_help () =
    workspace_switcher.close ();
    shutdown_confirm.close ();
    server_info_modal.close ();
    build_prompt.close ();
    help_box.toggle ()
  in
  let open_workspace_switcher () =
    help_box.close ();
    shutdown_confirm.close ();
    server_info_modal.close ();
    build_prompt.close ();
    workspace_switcher.open_ ()
  in
  let open_shutdown_confirm () =
    help_box.close ();
    workspace_switcher.close ();
    server_info_modal.close ();
    build_prompt.close ();
    shutdown_confirm.open_ ()
  in
  let open_server_info () =
    help_box.close ();
    workspace_switcher.close ();
    shutdown_confirm.close ();
    build_prompt.close ();
    server_info_modal.open_ ()
  in
  let open_build_prompt () =
    help_box.close ();
    workspace_switcher.close ();
    shutdown_confirm.close ();
    server_info_modal.close ();
    build_prompt.open_ ()
  in
  let diagnostics_view = Diagnostics_view.make ~state ~term_size in
  let jobs_view = Jobs_view.make ~state ~term_size in
  let trace_view = Trace_view.make ~state ~term_size in
  let builds_view = Builds_view.make ~state ~term_size in
  let active_pane =
    let* tab = Monitor_state.active_tab state in
    match tab with
    | Diagnostics -> diagnostics_view
    | Jobs -> jobs_view
    | Trace -> trace_view
    | Builds -> builds_view
  in
  let+ help_ui = help_box.ui
  and+ switcher_ui = workspace_switcher.ui
  and+ shutdown_ui = shutdown_confirm.ui
  and+ server_info_ui = server_info_modal.ui
  and+ build_prompt_ui = build_prompt.ui
  and+ status_bar = status_bar ~state ~term_size ~toggle_help
  and+ tab_bar = tab_bar ~state ~term_size
  and+ toast_ui = toast_bar ~state ~term_size
  and+ pane = active_pane in
  let show_concurrency_unavailable () =
    let message =
      if Monitor_state.is_connected state
      then "Live concurrency control unavailable on this Dune server."
      else "Not connected to Dune RPC server."
    in
    Monitor_state.set_toast state (Some { Monitor_state.Toast.kind = Error; message })
  in
  let keyboard_handler key =
    if shutdown_confirm.is_enabled ()
    then shutdown_confirm.handle_key key
    else (
      match key with
      | `ASCII 'q', _ ->
        on_quit ();
        `Handled
      | `ASCII '?', _ ->
        toggle_help ();
        `Handled
      | `ASCII '1', _ ->
        Monitor_state.set_active_tab state Diagnostics;
        `Handled
      | `ASCII '2', _ ->
        Monitor_state.set_active_tab state Jobs;
        `Handled
      | `ASCII '3', _ ->
        Monitor_state.set_active_tab state Trace;
        `Handled
      | `ASCII '4', _ ->
        Monitor_state.set_active_tab state Builds;
        `Handled
      | `Tab, [ `Shift ] ->
        Monitor_state.previous_tab state;
        `Handled
      | `Tab, _ ->
        Monitor_state.next_tab state;
        `Handled
      | `ASCII 'b', _ ->
        open_build_prompt ();
        `Handled
      | `ASCII 'P', _ ->
        Monitor_state.enqueue_action state Promote_all;
        `Handled
      | `ASCII 'f', _ ->
        Monitor_state.enqueue_action state Format;
        `Handled
      | `ASCII 't', _ ->
        Monitor_state.enqueue_action state Runtest;
        `Handled
      | `ASCII 'r', _ ->
        Monitor_state.enqueue_action state Flush_file_watcher;
        `Handled
      | `ASCII 'I', _ ->
        open_server_info ();
        `Handled
      | `ASCII '+', _ ->
        (match Monitor_state.current_concurrency state with
         | None -> show_concurrency_unavailable ()
         | Some concurrency ->
           Monitor_state.enqueue_action state (Set_concurrency (concurrency + 1)));
        `Handled
      | `ASCII '-', _ ->
        (match Monitor_state.current_concurrency state with
         | None -> show_concurrency_unavailable ()
         | Some concurrency ->
           if concurrency <= 1
           then
             Monitor_state.set_toast
               state
               (Some
                  { Monitor_state.Toast.kind = Info
                  ; message = "Concurrency is already at minimum (-j 1)."
                  })
           else Monitor_state.enqueue_action state (Set_concurrency (concurrency - 1)));
        `Handled
      | `ASCII 'W', _ ->
        open_workspace_switcher ();
        `Handled
      | `ASCII 'X', _ ->
        open_shutdown_confirm ();
        `Handled
      | `Escape, _ ->
        Monitor_state.set_toast state None;
        `Handled
      | _ -> `Unhandled)
  in
  Ui.zcat
    [ Ui.vcat [ status_bar; tab_bar; toast_ui; pane ]
    ; switcher_ui
    ; server_info_ui
    ; build_prompt_ui
    ; help_ui
    ; shutdown_ui
    ]
  |> Ui.keyboard_area keyboard_handler
;;
