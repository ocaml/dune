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

let has_ctrl_or_meta mods =
  List.exists mods ~f:(function
    | `Ctrl | `Meta -> true
    | `Shift -> false)
;;

let scroll_keyboard_handler (sb : Scrollbox.t) : Ui.key -> Ui.may_handle = function
  | _, mods when has_ctrl_or_meta mods -> `Unhandled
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
    (match current with
     | None ->
       (match dir with
        | `Next -> Some first
        | `Prev -> List.last items)
     | Some cur ->
       (match List.findi items ~f:(fun item -> equal item cur) with
        | None -> Some first
        | Some (_, idx) ->
          let n = List.length items in
          let next_idx =
            match dir with
            | `Next -> (idx + 1) mod n
            | `Prev -> (idx - 1 + n) mod n
          in
          List.nth items next_idx))
;;

let handle_expandable_list_key ~equal ~ids ~selected ~expanded sb = function
  | _, mods when has_ctrl_or_meta mods -> `Unhandled
  | `ASCII (('n' | 'N') as c), _ ->
    let dir = if Char.equal c 'n' then `Next else `Prev in
    Lwd.set selected (step_selection ~equal ~dir ids (Lwd.peek selected));
    `Handled
  | `Enter, _ ->
    let target =
      match Lwd.peek selected, ids with
      | Some id, ids when List.mem ids id ~equal -> Some id
      | _, first :: _ ->
        Lwd.set selected (Some first);
        Some first
      | _, [] -> None
    in
    (match target with
     | None -> `Unhandled
     | Some id ->
       let next =
         if Option.equal equal (Lwd.peek expanded) (Some id) then None else Some id
       in
       Lwd.set expanded next;
       `Handled)
  | key -> scroll_keyboard_handler sb key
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

let edit_line_key text (key : Ui.key) =
  match key with
  | `Backspace, mods when not (has_ctrl_or_meta mods) -> Some (backspace_utf_8 text)
  | `ASCII 'u', [ `Ctrl ] -> Some ""
  | `ASCII c, mods
    when (not (has_ctrl_or_meta mods)) && Char.code c >= 32 && Char.code c <= 126 ->
    Some (text ^ String.make 1 c)
  | `Uchar uchar, mods when not (has_ctrl_or_meta mods) -> Some (append_uchar text uchar)
  | _ -> None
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
    let hlen = String.length haystack in
    let rec matches_at i j =
      if j = nlen
      then true
      else
        Char.equal
          (Char.lowercase_ascii haystack.[i + j])
          (Char.lowercase_ascii needle.[j])
        && matches_at i (j + 1)
    in
    let rec loop i = if i + nlen > hlen then false else matches_at i 0 || loop (i + 1) in
    nlen = 0 || loop 0
  ;;

  let handle_key t (key : Ui.key) : Ui.may_handle =
    match Lwd.peek t with
    | Editing q ->
      (match key with
       | `Escape, mods when not (has_ctrl_or_meta mods) -> Lwd.set t Inactive
       | `Enter, mods when not (has_ctrl_or_meta mods) ->
         Lwd.set t (if String.is_empty q then Inactive else Active q)
       | _ -> Option.iter (edit_line_key q key) ~f:(fun q -> Lwd.set t (Editing q)));
      `Handled
    | Inactive ->
      (match key with
       | `ASCII '/', mods when not (has_ctrl_or_meta mods) ->
         Lwd.set t (Editing "");
         `Handled
       | _ -> `Unhandled)
    | Active q ->
      (match key with
       | `ASCII '/', mods when not (has_ctrl_or_meta mods) ->
         Lwd.set t (Editing q);
         `Handled
       | `Escape, mods when not (has_ctrl_or_meta mods) ->
         Lwd.set t Inactive;
         `Handled
       | _ -> `Unhandled)
  ;;

  let banner = function
    | Inactive -> None
    | Editing q ->
      Some
        (Ui.atom
           (I.hcat
              [ I.string helper_attr "Filter: "
              ; I.string user_feedback_attr q
              ; I.string active_tab_attr "_"
              ; I.string dim_attr "  (Enter apply, Esc clear)"
              ]))
    | Active q ->
      Some
        (Ui.atom
           (I.hcat
              [ I.string helper_attr "Filter: "
              ; I.string user_feedback_attr q
              ; I.string dim_attr "  ('/' edit, Esc clear)"
              ]))
  ;;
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

  let is_default_start_loc ({ Lexbuf.Loc.start; stop = _ } : Lexbuf.Loc.t) =
    start.pos_lnum <= 1 && start.pos_cnum - start.pos_bol <= 0
  ;;

  let open_loc_for_diagnostic (diag : Diagnostic.t) (loc : Lexbuf.Loc.t) =
    if is_default_start_loc loc
    then (
      match diag.promotion with
      | promo :: _ ->
        (match Promo_diff.first_diff_line promo with
         | Some line when line > 1 ->
           { loc with start = { loc.start with pos_lnum = line } }
         | Some _ | None -> loc)
      | [] -> loc)
    else loc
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
    let image_and_offsets =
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
        Ui.atom (I.string dim_attr msg), Diagnostic_id.Map.empty
      | messages ->
        let total = List.length messages in
        let max_w =
          List.fold_left
            messages
            ~init:(max 1 (t_width - 1))
            ~f:(fun acc (_, img) -> max acc (I.width img))
        in
        let _, _, offsets, rendered_rev =
          List.fold_left
            messages
            ~init:(0, 0, Diagnostic_id.Map.empty, [])
            ~f:(fun (index, y, offsets, acc) ((diag : Diagnostic.t), msg) ->
              let id = diag.id in
              let is_hidden = Collapse_state.is_hidden collapse_state id in
              let is_selected = Option.equal Diagnostic_id.equal selected (Some id) in
              let cursor =
                if is_selected then I.string active_tab_attr ">" else I.empty
              in
              let status =
                I.hcat
                  [ I.string divider_attr "["
                  ; I.string user_feedback_attr (string_of_int (index + 1))
                  ; I.string divider_attr "/"
                  ; I.string user_feedback_attr (string_of_int total)
                  ; I.string divider_attr "]"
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
                  [ I.string divider_attr "["
                  ; I.string helper_attr (if is_hidden then "+" else "-")
                  ; I.string divider_attr "]"
                  ]
              in
              let synopsis =
                if is_hidden
                then
                  I.hcat
                    [ I.hpad 1 0 @@ I.string divider_attr "["
                    ; synopsis_of_image ~attr:helper_attr ~t_width msg
                    ; I.string divider_attr "]"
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
              index + 1, y + Ui.layout_height node, offsets, node :: acc)
        in
        let rendered = List.rev rendered_rev in
        ( Ui.vcat
            (rendered @ [ Ui.atom @@ Drawing.horizontal_rule ~w:max_w ~attr:helper_attr ])
        , offsets )
    in
    let+ messages, _, _ = message_images
    and+ _, offsets = image_and_offsets
    and+ filter_state = Filter_bar.state filter
    and+ sb = Scrollbox.make scrollbox_state (Lwd.map ~f:fst image_and_offsets) in
    let selected () =
      match Lwd.peek selected_id with
      | None -> None
      | Some id ->
        List.find_map messages ~f:(fun ((d : Diagnostic.t), _) ->
          if Diagnostic_id.equal d.id id then Some d else None)
    in
    let keyboard_handler key =
      match Filter_bar.handle_key filter key with
      | `Handled -> `Handled
      | `Unhandled ->
        (match key with
         | _, mods when has_ctrl_or_meta mods -> `Unhandled
         | `ASCII 'm', _ ->
           update_collapse Collapse_state.toggle_all;
           `Handled
         | `ASCII 'w', _ ->
           Lwd.set hide_warnings (not (Lwd.peek hide_warnings));
           `Handled
         | `ASCII (('n' | 'N') as c), _ ->
           let dir = if Char.equal c 'n' then `Next else `Prev in
           let visible = List.map messages ~f:(fun ((d : Diagnostic.t), _) -> d.id) in
           let next =
             step_selection ~equal:Diagnostic_id.equal ~dir visible (Lwd.peek selected_id)
           in
           Lwd.set selected_id next;
           Option.iter next ~f:(fun id ->
             Option.iter (Diagnostic_id.Map.find offsets id) ~f:(fun y -> sb.scroll_to ~y));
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
                Error
                "Select a diagnostic with 'n' first to open in editor."
            | Some diag ->
              (match diag.loc with
               | None ->
                 Monitor_state.set_toast
                   state
                   Error
                   "Selected diagnostic has no source location."
               | Some loc ->
                 Monitor_state.request_open_loc state (open_loc_for_diagnostic diag loc)));
           `Handled
         | `ASCII 'y', _ ->
           (match selected () with
            | None ->
              Monitor_state.set_toast
                state
                Error
                "Select a diagnostic with 'n' first to copy."
            | Some diag ->
              let text =
                Drawing.pp_to_plain_string ~margin:max_int diag.message |> String.trim
              in
              Monitor_state.request_copy state text;
              Monitor_state.set_toast state Info "Copied diagnostic to clipboard.");
           `Handled
         | `ASCII 'Y', _ ->
           (match selected () with
            | None ->
              Monitor_state.set_toast
                state
                Error
                "Select a diagnostic with 'n' first to copy."
            | Some diag ->
              (match Option.bind diag.loc ~f:Clipboard.format_loc with
               | None ->
                 Monitor_state.set_toast
                   state
                   Error
                   "Selected diagnostic has no source location."
               | Some loc_s ->
                 Monitor_state.request_copy state loc_s;
                 Monitor_state.set_toast
                   state
                   Info
                   (Printf.sprintf "Copied %s to clipboard." loc_s)));
           `Handled
         | `ASCII 'p', _ ->
           (match selected () with
            | None ->
              Monitor_state.set_toast
                state
                Error
                "Select a diagnostic with 'n' first, or press 'P' to promote all."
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
  module Row_id = struct
    type t =
      | Job of Dune_rpc.Private.Job.Id.t
      | Slow_action of int

    let equal a b =
      match a, b with
      | Job a, Job b -> Ordering.is_eq (Dune_rpc.Private.Job.Id.compare a b)
      | Slow_action a, Slow_action b -> Int.equal a b
      | (Job _ | Slow_action _), _ -> false
    ;;
  end

  let pp_to_single_line pp =
    Drawing.pp_to_plain_string ~margin:max_int pp
    |> Drawing.sanitize_string
    |> String.trim
  ;;

  let format_pid pid = if pid > 0 then Int.to_string pid else "remote"

  let has_job_detail (job : Dune_rpc.Private.Job.t) =
    Option.is_some job.prog
    || Option.is_some job.dir
    || (not (List.is_empty job.targets))
    || job.job_slots > 1
    || not (List.is_empty job.categories)
  ;;

  let format_job_summary (job : Dune_rpc.Private.Job.t) =
    let base =
      match job.prog with
      | None -> pp_to_single_line job.description
      | Some prog ->
        let prog_name = Filename.basename prog |> Drawing.sanitize_string in
        (match job.targets with
         | [] ->
           let desc = pp_to_single_line job.description in
           if String.is_empty desc then prog_name else prog_name ^ " " ^ desc
         | [ target ] -> prog_name ^ " " ^ Drawing.sanitize_string target
         | first :: rest ->
           Printf.sprintf
             "%s %s (+%d)"
             prog_name
             (Drawing.sanitize_string first)
             (List.length rest))
    in
    let badges =
      List.filter_opt
        [ (if job.job_slots > 1
           then Some (Printf.sprintf "[%d slots]" job.job_slots)
           else None)
        ; (match job.categories with
           | [] -> None
           | cats ->
             Some ("[" ^ Drawing.sanitize_string (String.concat ~sep:"," cats) ^ "]"))
        ; Option.map job.dir ~f:(fun d -> "(" ^ Drawing.sanitize_string d ^ ")")
        ]
    in
    match badges with
    | [] -> base
    | bs -> base ^ " " ^ String.concat ~sep:" " bs
  ;;

  let format_active_meta
        ~(job : Dune_rpc.Private.Job.t)
        (proc : Monitor_state.Active_process.t)
    =
    let parts =
      List.filter_opt
        [ (if List.is_empty job.targets
           then (
             match proc.target_files with
             | [] -> None
             | [ t ] -> Some (Printf.sprintf "target=%s" t)
             | t :: rest -> Some (Printf.sprintf "target=%s (+%d)" t (List.length rest)))
           else None)
        ; (if job.job_slots <= 1
           then
             Option.bind proc.job_slots ~f:(fun s ->
               if s > 1 then Some (Printf.sprintf "slots=%d" s) else None)
           else None)
        ; Option.bind proc.queued ~f:(fun q ->
            if Time.Span.to_ns q >= 1_000_000
            then Some (Printf.sprintf "queued=%s" (Trace_event.format_span q))
            else None)
        ; (if List.is_empty job.categories
           then (
             match proc.categories with
             | [] -> None
             | cats -> Some (String.concat ~sep:"," cats))
           else None)
        ]
    in
    match parts with
    | [] -> ""
    | ps -> " [" ^ Drawing.sanitize_string (String.concat ~sep:" | " ps) ^ "]"
  ;;

  let render_job_detail ~active_proc ~completion (job : Dune_rpc.Private.Job.t) =
    let detail line = I.string dim_attr ("    " ^ Drawing.sanitize_string line) in
    let command_line =
      match job.prog with
      | Some prog -> Some ("Command: " ^ String.concat ~sep:" " (prog :: job.args))
      | None ->
        let desc = pp_to_single_line job.description in
        if String.is_empty desc then None else Some ("Description: " ^ desc)
    in
    let queued_line =
      Option.bind active_proc ~f:(fun (proc : Monitor_state.Active_process.t) ->
        Option.bind proc.queued ~f:(fun q ->
          if Time.Span.to_ns q >= 1_000_000
          then Some ("Queued: " ^ Trace_event.format_span q)
          else None))
    in
    let completion_line =
      Option.map completion ~f:(fun (elapsed, exit_code) ->
        let elapsed_str =
          match elapsed with
          | Some span -> Trace_event.format_span span
          | None -> "-"
        in
        let exit_str =
          match exit_code with
          | Some code -> Int.to_string code
          | None -> "signal/cancelled"
        in
        Printf.sprintf "Elapsed: %s | Exit: %s" elapsed_str exit_str)
    in
    let lines =
      List.filter_opt
        [ command_line
        ; Option.map job.dir ~f:(fun dir -> "Dir: " ^ dir)
        ; (match job.targets with
           | [] -> None
           | targets -> Some ("Targets: " ^ String.concat ~sep:", " targets))
        ; (if job.job_slots > 1
           then Some (Printf.sprintf "Slots: %d" job.job_slots)
           else None)
        ; (match job.categories with
           | [] -> None
           | cats -> Some ("Categories: " ^ String.concat ~sep:", " cats))
        ; queued_line
        ; completion_line
        ]
    in
    match List.map lines ~f:detail with
    | [] -> [ I.string dim_attr "    No additional job details." ]
    | ls -> ls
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
    let detail line = I.string dim_attr ("    " ^ Drawing.sanitize_string line) in
    let base, out, err =
      match a.kind with
      | Sandbox ->
        ( List.filter_opt
            [ Option.map a.dir ~f:(fun dir -> "Dir: " ^ dir); Some "Categories: sandbox" ]
        , []
        , [] )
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
        let status_line =
          match status with
          | Ok -> "Status: exit 0"
          | Exit_code code -> Printf.sprintf "Status: exit %d" code
          | Error err -> "Status: " ^ err
        in
        let preview ~prefix = function
          | Some s when not (String.is_empty s) -> render_output_preview ~prefix s
          | _ -> []
        in
        ( List.filter_opt
            [ Some ("Command: " ^ command)
            ; Option.map a.dir ~f:(fun dir -> "Dir: " ^ dir)
            ; (match target_files with
               | [] -> None
               | ts -> Some ("Targets: " ^ String.concat ~sep:", " ts))
            ; (match categories with
               | [] -> None
               | cats -> Some ("Categories: " ^ String.concat ~sep:", " cats))
            ; Some status_line
            ]
        , preview ~prefix:"Stdout" stdout
        , preview ~prefix:"Stderr" stderr )
    in
    match List.map base ~f:detail @ out @ err with
    | [] -> [ I.string dim_attr "    No additional action details." ]
    | all -> all
  ;;

  let make ~state ~term_size =
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let selected_row = Lwd.var None in
    let expanded_row = Lwd.var None in
    let sorted_jobs =
      let+ jobs = Monitor_state.jobs state in
      List.sort jobs ~compare:(fun a b ->
        Float.compare
          (Dune_rpc.Private.Job.started_at a)
          (Dune_rpc.Private.Job.started_at b))
    in
    let selectable_ids =
      let+ jobs = sorted_jobs
      and+ slowest = Monitor_state.slowest_actions state
      and+ completed = Monitor_state.completed_jobs state in
      let live =
        List.filter_map jobs ~f:(fun job ->
          if has_job_detail job
          then Some (Row_id.Job (Dune_rpc.Private.Job.id job))
          else None)
      in
      let bottom =
        match slowest, completed with
        | _ :: _, _ ->
          List.map slowest ~f:(fun (a : Monitor_state.Slow_action.t) ->
            Row_id.Slow_action a.id)
        | [], _ :: _ ->
          List.map completed ~f:(fun (c : Monitor_state.Completed_job.t) ->
            Row_id.Job c.job.id)
        | [], [] -> []
      in
      live @ bottom
    in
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
      let+ jobs = sorted_jobs
      and+ active_procs = Monitor_state.active_processes state
      and+ slowest = Monitor_state.slowest_actions state
      and+ completed = Monitor_state.completed_jobs state
      and+ now = Monitor_state.now state
      and+ selected = Lwd.get selected_row
      and+ expanded = Lwd.get expanded_row
      and+ { Drawing.Size.width = w; _ } = term_size in
      let is_selected_row id = Option.equal Row_id.equal selected (Some id) in
      let is_expanded_row id = Option.equal Row_id.equal expanded (Some id) in
      let rule = Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 (w - 1)) in
      let running_lines =
        match jobs with
        | [] -> [ I.string dim_attr "No running jobs." ]
        | jobs ->
          let header =
            I.string
              A.(st bold ++ fg yellow)
              (Printf.sprintf " %-8s %-9s %s" "PID" "ELAPSED" "COMMAND")
          in
          let rows =
            List.concat_map jobs ~f:(fun job ->
              let row_id = Row_id.Job (Dune_rpc.Private.Job.id job) in
              let is_sel = is_selected_row row_id in
              let prefix = if is_sel then ">" else " " in
              let pid = Dune_rpc.Private.Job.pid job in
              let pid_str = format_pid pid in
              let started_at = Time.of_epoch_secs (Dune_rpc.Private.Job.started_at job) in
              let elapsed =
                Time.Span.max Time.Span.zero (Time.diff now started_at)
                |> Time.Span.to_secs
              in
              let elapsed_str = Printf.sprintf "%.1fs" elapsed in
              let active_proc = if pid > 0 then Int.Map.find active_procs pid else None in
              let summary = format_job_summary job in
              let meta =
                match active_proc with
                | None -> ""
                | Some proc -> format_active_meta ~job proc
              in
              let row_attr = if is_sel then active_tab_attr else A.empty in
              let meta_attr = if is_sel then active_tab_attr else dim_attr in
              let row =
                I.hcat
                  [ I.string
                      (if is_sel then active_tab_attr else user_feedback_attr)
                      (Printf.sprintf "%s%-8s " prefix pid_str)
                  ; I.string
                      (if is_sel then active_tab_attr else ok_attr)
                      (Printf.sprintf "%-9s " elapsed_str)
                  ; I.string row_attr summary
                  ; I.string meta_attr meta
                  ]
              in
              if is_expanded_row row_id
              then row :: render_job_detail ~active_proc ~completion:None job
              else [ row ])
          in
          header :: rule :: rows
      in
      let bottom_lines =
        match slowest, completed with
        | _ :: _, _ ->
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
            List.concat_map slowest ~f:(fun (a : Monitor_state.Slow_action.t) ->
              let row_id = Row_id.Slow_action a.id in
              let is_sel = is_selected_row row_id in
              let prefix = if is_sel then ">" else " " in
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
                if is_sel then active_tab_attr else if failed then error_attr else A.empty
              in
              let row =
                I.hcat
                  [ I.string
                      (if is_sel then active_tab_attr else helper_attr)
                      (Printf.sprintf "%s%-9s " prefix wall)
                  ; I.string row_attr (Printf.sprintf "%-9s " cpu)
                  ; I.string row_attr (Printf.sprintf "%-9s " rss)
                  ; I.string row_attr (Drawing.sanitize_string a.label)
                  ]
              in
              if is_expanded_row row_id then row :: render_slow_detail a else [ row ])
          in
          I.void 0 1 :: title :: rule :: rows
        | [], _ :: _ ->
          let title =
            I.string
              helper_attr
              (Printf.sprintf "Completed jobs (slowest %d)" (List.length completed))
          in
          let header =
            I.string
              A.(st bold ++ fg yellow)
              (Printf.sprintf " %-8s %-9s %-8s %s" "PID" "ELAPSED" "EXIT" "COMMAND")
          in
          let rows =
            List.concat_map
              completed
              ~f:(fun { Monitor_state.Completed_job.job; elapsed; exit_code } ->
                let row_id = Row_id.Job (Dune_rpc.Private.Job.id job) in
                let is_sel = is_selected_row row_id in
                let prefix = if is_sel then ">" else " " in
                let pid_str = format_pid (Dune_rpc.Private.Job.pid job) in
                let elapsed_str =
                  match elapsed with
                  | Some span -> Trace_event.format_span span
                  | None -> "-"
                in
                let exit_str, exit_attr =
                  match exit_code with
                  | Some 0 -> "ok", ok_attr
                  | Some n -> Printf.sprintf "exit %d" n, error_attr
                  | None -> "-", dim_attr
                in
                let summary = format_job_summary job in
                let row_attr = if is_sel then active_tab_attr else A.empty in
                let row =
                  I.hcat
                    [ I.string
                        (if is_sel then active_tab_attr else user_feedback_attr)
                        (Printf.sprintf "%s%-8s " prefix pid_str)
                    ; I.string row_attr (Printf.sprintf "%-9s " elapsed_str)
                    ; I.string
                        (if is_sel then active_tab_attr else exit_attr)
                        (Printf.sprintf "%-8s " exit_str)
                    ; I.string row_attr summary
                    ]
                in
                if is_expanded_row row_id
                then
                  row
                  :: render_job_detail
                       ~active_proc:None
                       ~completion:(Some (elapsed, exit_code))
                       job
                else [ row ])
          in
          [ I.string A.empty ""; title; header; rule ] @ rows
        | [], [] -> []
      in
      Ui.atom (I.vcat (running_lines @ bottom_lines))
    in
    let+ info_header = info_header
    and+ ids = selectable_ids
    and+ sb = Scrollbox.make scrollbox_state content in
    let keyboard_handler =
      handle_expandable_list_key
        ~equal:Row_id.equal
        ~ids
        ~selected:selected_row
        ~expanded:expanded_row
        sb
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
      | File_watcher, (File_watcher_warning _ | File_watcher_event _) -> true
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

  let effective_pause_state ~generation = function
    | Paused { generation = paused_gen; _ } when paused_gen <> generation -> Live
    | pstate -> pstate
  ;;

  let attr_of_event (ev : Trace_event.t) =
    match ev.kind with
    | Process_finish { status; _ } when not (Trace_event.Exit_status.is_ok status) ->
      error_attr
    | Process_finish _ | Process_start _ -> user_feedback_attr
    | Sandbox _ -> helper_attr
    | Build_finish { stats = { outcome = Some Failure; _ }; _ } -> error_attr
    | Build_restart _ -> helper_attr
    | Build_start _ | Build_finish _ -> ok_attr
    | File_watcher_warning _ -> error_attr
    | File_watcher_event _ -> user_feedback_attr
    | Promote _ -> ok_attr
    | Log _ -> helper_attr
    | Cache_hit _ -> ok_attr
    | Cache_miss _ -> helper_attr
    | Gc _ -> A.(fg magenta)
    | Config_init _ -> ok_attr
    | Config_exit -> divider_attr
    | Generic _ -> A.empty
  ;;

  let make ~state ~term_size =
    let filter = Filter_bar.create () in
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let pause_state = Lwd.var Live in
    let category_filter = Lwd.var Category_filter.All in
    let header =
      let+ summary = Monitor_state.trace_summary state
      and+ rpc_info = Monitor_state.server_info state
      and+ pstate = Lwd.get pause_state
      and+ filter = Lwd.get category_filter
      and+ { Drawing.Size.width = w; _ } = term_size in
      let pstate = effective_pause_state ~generation:summary.generation pstate in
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
        | Some heap, _ -> Printf.sprintf " | Heap: %s" (Bytes_unit.pp heap)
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
      let shown =
        match effective_pause_state ~generation:summary.generation pstate with
        | Live -> events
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
    and+ events = Monitor_state.trace_events state
    and+ summary = Monitor_state.trace_summary state
    and+ filter_state = Filter_bar.state filter
    and+ sb = Scrollbox.make scrollbox_state content in
    let keyboard_handler key =
      match Filter_bar.handle_key filter key with
      | `Handled -> `Handled
      | `Unhandled ->
        (match key with
         | _, mods when has_ctrl_or_meta mods -> `Unhandled
         | `ASCII ' ', _ ->
           let next =
             match
               effective_pause_state ~generation:summary.generation (Lwd.peek pause_state)
             with
             | Paused _ -> Live
             | Live ->
               Paused
                 { events; total = summary.total_events; generation = summary.generation }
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

  let parallelism_str ~dur ~process_elapsed =
    match dur, process_elapsed with
    | Some d, Some p ->
      let d_ns = Time.Span.to_ns d in
      let p_ns = Time.Span.to_ns p in
      if d_ns > 0 && p_ns > 0
      then Printf.sprintf "%.1fx" (float_of_int p_ns /. float_of_int d_ns)
      else "-"
    | _ -> "-"
  ;;

  let render_detail (r : Monitor_state.Build_round.t) =
    let restart_duration =
      match r.status with
      | Running -> None
      | Finished { stats; _ } -> stats.restart_duration
    in
    let restarts_line =
      match restart_duration, r.restarts with
      | Some span, n when Time.Span.to_ns span > 0 || n > 0 ->
        Some
          (Printf.sprintf "Restarts: %d (overhead %s)" n (Trace_event.format_span span))
      | None, n when n > 0 -> Some (Printf.sprintf "Restarts: %d" n)
      | _ -> None
    in
    let processes_line, memo_line =
      match r.status with
      | Running -> None, None
      | Finished { dur; stats } ->
        let processes =
          match stats.process_count, stats.process_elapsed with
          | Some count, Some elapsed ->
            Some
              (Printf.sprintf
                 "Processes: %d (action time %s, parallelism %s)"
                 count
                 (Trace_event.format_span elapsed)
                 (parallelism_str ~dur ~process_elapsed:stats.process_elapsed))
          | Some count, None -> Some (Printf.sprintf "Processes: %d" count)
          | _ -> None
        in
        let memo =
          match stats.memo_compute_nodes, stats.memo_restore_nodes with
          | Some comp, Some rest ->
            Some (Printf.sprintf "Memo: %d computed, %d restored" comp rest)
          | _ -> None
        in
        processes, memo
    in
    let lines =
      List.filter_opt
        [ restarts_line
        ; (match r.reasons with
           | [] -> None
           | rs -> Some ("Reasons: " ^ String.concat ~sep:", " rs))
        ; (match r.triggers with
           | [] -> None
           | ts -> Some ("Triggers: " ^ String.concat ~sep:", " ts))
        ; processes_line
        ; memo_line
        ]
      |> List.map ~f:(fun line ->
        I.string dim_attr ("    " ^ Drawing.sanitize_string line))
    in
    match lines with
    | [] -> [ I.string dim_attr "    No additional round details." ]
    | ls -> ls
  ;;

  let make ~state ~term_size =
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let selected_run = Lwd.var None in
    let expanded_run = Lwd.var None in
    let content =
      let+ rounds = Monitor_state.build_rounds state
      and+ selected = Lwd.get selected_run
      and+ expanded = Lwd.get expanded_run
      and+ { Drawing.Size.width = w; _ } = term_size in
      match rounds with
      | [] -> Ui.atom (I.string dim_attr "No build rounds recorded yet.")
      | rounds ->
        let header =
          I.string
            A.(st bold ++ fg yellow)
            (Printf.sprintf
               "%-7s %-8s %-9s %-6s %-6s %-14s %-11s %s"
               "RUN"
               "OUTCOME"
               "WALL"
               "PROCS"
               "PAR"
               "RULES(v/d/f)"
               "RSS"
               "TRIGGER")
        in
        let rule = Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 (w - 1)) in
        let rows =
          List.concat_map rounds ~f:(fun (r : Monitor_state.Build_round.t) ->
            let is_selected = Option.equal Round_id.equal selected (Some r.id) in
            let is_expanded = Option.equal Round_id.equal expanded (Some r.id) in
            let prefix = if is_selected then ">" else " " in
            let run_str =
              Printf.sprintf "%s#%-5d" prefix (Trace_event.Run_id.to_int r.run_id)
            in
            let outcome_str, outcome_attr, wall_str, procs_str, par_str, rules_str =
              match r.status with
              | Running -> "running", user_feedback_attr, "-", "-", "-", "-"
              | Finished { dur; stats } ->
                let outcome_str, outcome_attr =
                  match stats.outcome with
                  | Some Success -> "ok", ok_attr
                  | Some Failure -> "failed", error_attr
                  | Some other ->
                    ( Drawing.sanitize_string (Trace_event.Build_outcome.to_string other)
                    , helper_attr )
                  | None -> "done", helper_attr
                in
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
                let par_str =
                  parallelism_str ~dur ~process_elapsed:stats.process_elapsed
                in
                let rules_str =
                  match stats.validated, stats.discovered, stats.failed with
                  | Some v, Some d, Some fail -> Printf.sprintf "%d/%d/%d" v d fail
                  | Some v, None, Some fail -> Printf.sprintf "%d/-/%d" v fail
                  | _ -> "-"
                in
                outcome_str, outcome_attr, wall_str, procs_str, par_str, rules_str
            in
            let rss_str =
              match r.maxrss with
              | Some rss when rss > 0 -> format_rss_mb rss
              | _ -> "-"
            in
            let trigger_str =
              match r.triggers, r.reasons with
              | p :: _, _ -> Drawing.sanitize_string p
              | [], reason :: _ -> Drawing.sanitize_string reason
              | [], [] -> ""
            in
            let row_attr = if is_selected then active_tab_attr else A.empty in
            let row =
              I.hcat
                [ I.string
                    (if is_selected then active_tab_attr else user_feedback_attr)
                    (Printf.sprintf "%-7s " run_str)
                ; I.string
                    (if is_selected then active_tab_attr else outcome_attr)
                    (Printf.sprintf "%-8s " outcome_str)
                ; I.string row_attr (Printf.sprintf "%-9s " wall_str)
                ; I.string row_attr (Printf.sprintf "%-6s " procs_str)
                ; I.string row_attr (Printf.sprintf "%-6s " par_str)
                ; I.string row_attr (Printf.sprintf "%-14s " rules_str)
                ; I.string row_attr (Printf.sprintf "%-11s " rss_str)
                ; I.string row_attr trigger_str
                ]
            in
            if is_expanded then row :: render_detail r else [ row ])
        in
        Ui.atom (I.vcat (header :: rule :: rows))
    in
    let+ rounds = Monitor_state.build_rounds state
    and+ sb = Scrollbox.make scrollbox_state content in
    let ids = List.map rounds ~f:(fun (r : Monitor_state.Build_round.t) -> r.id) in
    let keyboard_handler =
      handle_expandable_list_key
        ~equal:Round_id.equal
        ~ids
        ~selected:selected_run
        ~expanded:expanded_run
        sb
    in
    sb.ui |> Ui.keyboard_area keyboard_handler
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

let on_left_click ui f =
  Ui.mouse_area
    (fun ~x:_ ~y:_ -> function
       | `Left ->
         f ();
         `Handled
       | _ -> `Unhandled)
    ui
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
    on_left_click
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
        [ I.string helper_attr "["
        ; I.string user_feedback_attr "?"
        ; I.string helper_attr "]"
        ]
    in
    on_left_click (Ui.atom image) toggle_help
  in
  let+ { Drawing.Size.width = w; _ } = term_size
  and+ pp = Monitor_state.status_pp state
  and+ pending_promotions = Monitor_state.pending_promotions state in
  let width = max 1 w in
  let status = Drawing.pp_to_image ~w:width (Pp.hbox pp) in
  let promo_badge =
    match List.length pending_promotions with
    | 0 -> I.empty
    | n ->
      I.string
        user_feedback_attr
        (Printf.sprintf " [%d promo%s: v]" n (if n = 1 then "" else "s"))
  in
  let remaining = max 0 (w - Ui.layout_width help_button) in
  let status =
    I.hcat [ I.char helper_attr ' ' 1 1; status; promo_badge; I.char helper_attr ' ' 1 1 ]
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

module Modal = struct
  type t =
    | None
    | Help
    | Workspaces of { selected : int }
    | Shutdown_confirm
    | Server_info
    | Build_prompt of
        { input : string
        ; preset : int option
        }
    | Promotions of
        { selected : int
        ; diff_preview : (string * I.t) option
        }

  type state =
    { active : t Lwd.var
    ; focus : Nottui.Focus.handle
    }

  let create () = { active = Lwd.var None; focus = Nottui.Focus.make () }

  let open_ t modal =
    Nottui.Focus.request t.focus;
    Lwd.set t.active modal
  ;;

  let close t =
    Nottui.Focus.release t.focus;
    Lwd.set t.active None
  ;;

  let set t modal = Lwd.set t.active modal
  let peek t = Lwd.peek t.active

  let help_screen_lines =
    [ "Press 'q' to quit"
    ; "Press '?' to toggle this screen"
    ; "Press 1-4 to select a pane, Tab for next, Shift-Tab for previous"
    ; "Navigate: arrows/hjkl, PgUp/PgDn, g/G or Home/End, mouse"
    ; "Diagnostics: 'n'/'N', Enter, 'd' diff, 'o' open, 'y'/'Y' copy, 'm'/'w'"
    ; "Filter Diagnostics/Trace: '/' search, Enter apply, Esc clear"
    ; "Trace: Space pause/resume, 'c' cycle category filter"
    ; "Jobs/Builds: 'n'/'N' select row, Enter toggle details"
    ; "Actions: 'b' build, 'v' promotions, 'p'/'P' promote, 'f' fmt, 't' runtest"
    ; "Concurrency: '+'/'-' adjust concurrency (-j)"
    ; "Server: 'I' info, 'W' workspaces, 'r' flush watcher, 'X' (twice) shutdown"
    ]
  ;;

  let build_presets = [| "@check"; "@all"; "@runtest"; "@doc"; "@install" |]

  let render_presets ~selected =
    let items =
      Array.to_list build_presets
      |> List.mapi ~f:(fun i name ->
        let attr =
          if Option.equal Int.equal selected (Some i)
          then active_tab_attr
          else user_feedback_attr
        in
        I.string attr (" " ^ name ^ " "))
    in
    I.hcat (I.string dim_attr " " :: items)
  ;;

  let field_line label value =
    I.hcat
      [ I.string helper_attr (label ^ ": ")
      ; I.string A.empty (Drawing.sanitize_string value)
      ]
  ;;

  let bool_flag b = if b then "on" else "off"

  let display_source ~workspace_root source =
    Option.bind workspace_root ~f:(fun root ->
      String.drop_prefix source ~prefix:(Path.External.to_string root ^ "/"))
    |> Option.value ~default:source
  ;;

  let promotion_kind_badge = function
    | `File -> I.string helper_attr "[FILE]"
    | `Create_directory -> I.string ok_attr "[MKDIR]"
    | `Delete -> I.string error_attr "[DELETE]"
  ;;

  let open_shutdown_confirm t ~state =
    open_ t Shutdown_confirm;
    Monitor_state.set_toast
      state
      Error
      "Press 'X' again to shut down Dune server, any other key to cancel."
  ;;

  let cancel_shutdown t ~state =
    close t;
    Monitor_state.set_toast state Info "Shutdown cancelled."
  ;;

  let handle_shutdown_key t ~state : Ui.key -> Ui.may_handle = function
    | _, mods when has_ctrl_or_meta mods -> `Handled
    | `ASCII 'X', _ ->
      close t;
      Monitor_state.enqueue_action state Shutdown;
      `Handled
    | _ ->
      cancel_shutdown t ~state;
      `Handled
  ;;

  let consume_mouse ~x:_ ~y:_ = function
    | `Left | `Middle | `Right | `Scroll _ -> `Handled
  ;;

  let close_on_mouse t ~x:_ ~y:_ = function
    | `Left | `Middle | `Right | `Scroll _ ->
      close t;
      `Handled
  ;;

  let ui t ~state ~term_size =
    let frame spec =
      let+ focus = Nottui.Focus.status t.focus
      and+ size = term_size
      and+ title, title_attr, body, mouse_handler, keyboard_handler = spec in
      body
      |> I.pad ~l:1 ~r:1 ~t:1 ~b:1
      |> Drawing.centered_box ~attr:divider_attr ~title ~title_attr ~size
      |> Ui.atom
      |> Ui.mouse_area mouse_handler
      |> Ui.keyboard_area ~focus keyboard_handler
    in
    let* modal = Lwd.get t.active in
    match modal with
    | None -> Lwd.return Ui.empty
    | Help ->
      let img = List.map help_screen_lines ~f:(I.string helper_attr) |> I.vcat in
      let body =
        I.vcat
          [ img
          ; I.string A.empty ""
          ; I.string helper_attr "🐪 Developed by the Dune team 🐪"
            |> I.hsnap ~align:`Middle (I.width img)
          ]
      in
      let keyboard_handler : Ui.key -> Ui.may_handle = function
        | _, mods when has_ctrl_or_meta mods -> `Handled
        | _ ->
          close t;
          `Handled
      in
      frame (Lwd.return ("Help", helper_attr, body, close_on_mouse t, keyboard_handler))
    | Workspaces { selected } ->
      frame
        (let+ workspaces = Monitor_state.workspaces state
         and+ active_root = Monitor_state.workspace_root state in
         let n = List.length workspaces in
         let sel = if n = 0 then 0 else max 0 (min selected (n - 1)) in
         let body_lines =
           match workspaces with
           | [] -> [ I.string dim_attr "No running Dune RPC instances found." ]
           | ws ->
             List.mapi ws ~f:(fun i (inst : Workspace_registry.Instance.t) ->
               let is_sel = i = sel in
               let is_active =
                 Option.equal Path.External.equal active_root (Some inst.root)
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
                 if is_sel
                 then active_tab_attr
                 else if is_active
                 then ok_attr
                 else A.empty
               in
               I.string attr text)
         in
         let footer = I.string dim_attr "j/k move, Enter switch, r refresh, Esc close" in
         let body = I.vcat (body_lines @ [ I.string A.empty ""; footer ]) in
         let current_selected () =
           match peek t with
           | Workspaces { selected } -> selected
           | _ -> selected
         in
         let keyboard_handler : Ui.key -> Ui.may_handle = function
           | _, mods when has_ctrl_or_meta mods -> `Handled
           | (`Escape | `ASCII 'W' | `ASCII 'q'), _ ->
             close t;
             `Handled
           | (`Arrow `Down | `ASCII 'j'), _ ->
             let count = List.length workspaces in
             if count > 0
             then (
               let cur = max 0 (min (current_selected ()) (count - 1)) in
               set t (Workspaces { selected = (cur + 1) mod count }));
             `Handled
           | (`Arrow `Up | `ASCII 'k'), _ ->
             let count = List.length workspaces in
             if count > 0
             then (
               let cur = max 0 (min (current_selected ()) (count - 1)) in
               set t (Workspaces { selected = (cur - 1 + count) mod count }));
             `Handled
           | `ASCII 'r', _ ->
             Monitor_state.request_workspaces_refresh state;
             `Handled
           | `Enter, _ ->
             let count = List.length workspaces in
             if count > 0
             then (
               let idx = max 0 (min (current_selected ()) (count - 1)) in
               Option.iter (List.nth workspaces idx) ~f:(fun inst ->
                 Monitor_state.request_workspace_switch state inst));
             close t;
             `Handled
           | _ -> `Handled
         in
         "Workspaces", helper_attr, body, consume_mouse, keyboard_handler)
    | Shutdown_confirm ->
      let body =
        I.vcat
          [ I.string error_attr "Press 'X' again to shut down Dune server."
          ; I.string dim_attr "Press any other key or click to cancel."
          ]
      in
      let mouse_handler ~x:_ ~y:_ = function
        | `Left | `Middle | `Right | `Scroll _ ->
          cancel_shutdown t ~state;
          `Handled
      in
      frame
        (Lwd.return
           ( "Confirm Shutdown"
           , error_attr
           , body
           , mouse_handler
           , handle_shutdown_key t ~state ))
    | Server_info ->
      frame
        (let+ server_info = Monitor_state.server_info state
         and+ summary = Monitor_state.trace_summary state in
         let trace_lines =
           match summary.server_info with
           | None -> []
           | Some { version; pid; root } ->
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
         let body = I.vcat (trace_lines @ rpc_lines @ [ I.string A.empty ""; footer ]) in
         let keyboard_handler : Ui.key -> Ui.may_handle = function
           | _, mods when has_ctrl_or_meta mods -> `Handled
           | (`Escape | `ASCII 'I' | `ASCII 'q'), _ ->
             close t;
             `Handled
           | `ASCII 'r', _ ->
             Monitor_state.request_server_info_refresh state;
             `Handled
           | _ -> `Handled
         in
         "Server Info", helper_attr, body, close_on_mouse t, keyboard_handler)
    | Build_prompt { input; preset } ->
      let prompt_line =
        I.hcat
          [ I.string helper_attr "Target(s): "
          ; I.string user_feedback_attr input
          ; I.string active_tab_attr "_"
          ]
      in
      let presets_header = I.string dim_attr "Presets (Tab / Up/Down):" in
      let presets_line = render_presets ~selected:preset in
      let footer = I.string dim_attr "Enter build, Ctrl-U clear, Esc cancel" in
      let body =
        I.vcat
          [ prompt_line
          ; I.string A.empty ""
          ; presets_header
          ; presets_line
          ; I.string A.empty ""
          ; footer
          ]
      in
      let current () =
        match peek t with
        | Build_prompt { input; preset } -> input, preset
        | _ -> input, preset
      in
      let select_preset idx =
        set t (Build_prompt { input = build_presets.(idx); preset = Some idx })
      in
      let keyboard_handler : Ui.key -> Ui.may_handle = function
        | `Escape, mods when not (has_ctrl_or_meta mods) ->
          close t;
          `Handled
        | `Enter, mods when not (has_ctrl_or_meta mods) ->
          let text, _ = current () in
          (match String.extract_blank_separated_words text with
           | [] -> `Handled
           | targets ->
             close t;
             Monitor_state.enqueue_action state (Build_targets targets);
             `Handled)
        | (`Tab | `Arrow `Down), mods when not (has_ctrl_or_meta mods) ->
          let _, cur_preset = current () in
          let n = Array.length build_presets in
          let next =
            match cur_preset with
            | None -> 0
            | Some i -> (i + 1) mod n
          in
          select_preset next;
          `Handled
        | `Arrow `Up, mods when not (has_ctrl_or_meta mods) ->
          let _, cur_preset = current () in
          let n = Array.length build_presets in
          let next =
            match cur_preset with
            | None -> n - 1
            | Some i -> (i - 1 + n) mod n
          in
          select_preset next;
          `Handled
        | key ->
          let text, _ = current () in
          Option.iter (edit_line_key text key) ~f:(fun input ->
            set t (Build_prompt { input; preset = None }));
          `Handled
      in
      frame
        (Lwd.return ("Build Targets", helper_attr, body, consume_mouse, keyboard_handler))
    | Promotions { selected; diff_preview } ->
      frame
        (let+ promotions = Monitor_state.pending_promotions state
         and+ workspace_root = Monitor_state.workspace_root state
         and+ { Drawing.Size.height; _ } = term_size in
         let module Pending = Dune_rpc.Private.Pending_promotion in
         let n = List.length promotions in
         let sel = if n = 0 then 0 else max 0 (min selected (n - 1)) in
         let selected_source =
           Option.map (List.nth promotions sel) ~f:(fun (p : Pending.t) -> p.source)
         in
         let body_lines =
           match promotions with
           | [] -> [ I.string dim_attr "No pending promotions." ]
           | ps ->
             List.mapi ps ~f:(fun i (promo : Pending.t) ->
               let is_sel = i = sel in
               let prefix = if is_sel then "> " else "  " in
               let text =
                 display_source ~workspace_root promo.source |> Drawing.sanitize_string
               in
               let row_attr = if is_sel then active_tab_attr else A.empty in
               I.hcat
                 [ I.string row_attr prefix
                 ; promotion_kind_badge promo.kind
                 ; I.string row_attr (" " ^ text)
                 ])
         in
         let diff_lines =
           match diff_preview, selected_source with
           | Some (src, img), Some sel_src when String.equal src sel_src ->
             let max_diff_h = max 3 (height - List.length body_lines - 8) in
             let img =
               if I.height img > max_diff_h
               then I.vcrop 0 (I.height img - max_diff_h) img
               else img
             in
             [ I.string A.empty ""; img ]
           | _ -> []
         in
         let footer =
           I.string dim_attr "j/k move, d diff, p/P promote, r refresh, Esc close"
         in
         let title = if n = 0 then "Promotions" else Printf.sprintf "Promotions (%d)" n in
         let body = I.vcat (body_lines @ diff_lines @ [ I.string A.empty ""; footer ]) in
         let current () =
           match peek t with
           | Promotions { selected; diff_preview } -> selected, diff_preview
           | _ -> selected, diff_preview
         in
         let selected_item () =
           let cur, _ = current () in
           List.nth promotions (max 0 (min cur (n - 1)))
         in
         let keyboard_handler : Ui.key -> Ui.may_handle = function
           | _, mods when has_ctrl_or_meta mods -> `Handled
           | (`Escape | `ASCII 'q' | `ASCII 'v'), _ ->
             close t;
             `Handled
           | (`Arrow `Down | `ASCII 'j'), _ ->
             if n > 0
             then (
               let cur, _ = current () in
               let cur = max 0 (min cur (n - 1)) in
               set t (Promotions { selected = (cur + 1) mod n; diff_preview = None }));
             `Handled
           | (`Arrow `Up | `ASCII 'k'), _ ->
             if n > 0
             then (
               let cur, _ = current () in
               let cur = max 0 (min cur (n - 1)) in
               set t (Promotions { selected = (cur - 1 + n) mod n; diff_preview = None }));
             `Handled
           | `ASCII 'd', _ ->
             (match selected_item () with
              | None -> ()
              | Some promo ->
                let cur, cur_preview = current () in
                let diff_preview : _ option =
                  match cur_preview with
                  | Some (cur_src, _) when String.equal cur_src promo.source -> None
                  | _ ->
                    let img =
                      match promo.kind, promo.correction with
                      | `File, Some correction ->
                        Promo_diff.of_paths ~source:promo.source ~correction
                        |> Promo_diff.render
                      | (`Create_directory | `Delete | `File), _ ->
                        Promo_diff.render
                          [ Promo_diff.Note
                              "(inline diff only available for [FILE] promotions)"
                          ]
                    in
                    Some (promo.source, img)
                in
                set t (Promotions { selected = cur; diff_preview }));
             `Handled
           | `ASCII 'p', _ ->
             Option.iter (selected_item ()) ~f:(fun promo ->
               Monitor_state.enqueue_action state (Promote_files [ promo.source ]));
             `Handled
           | `ASCII 'P', _ ->
             Monitor_state.enqueue_action state Promote_all;
             `Handled
           | `ASCII 'r', _ ->
             Monitor_state.enqueue_action
               state
               (Refresh_pending_promotions { notify_errors = true });
             `Handled
           | _ -> `Handled
         in
         title, helper_attr, body, consume_mouse, keyboard_handler)
  ;;
end

let document ~state ~term_size ~on_quit =
  let modal = Modal.create () in
  let toggle_help () =
    match Modal.peek modal with
    | Help -> Modal.close modal
    | _ -> Modal.open_ modal Help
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
  let+ modal_ui = Modal.ui modal ~state ~term_size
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
    Monitor_state.set_toast state Error message
  in
  let keyboard_handler key =
    match Modal.peek modal with
    | Shutdown_confirm -> Modal.handle_shutdown_key modal ~state key
    | _ ->
      (match key with
       | _, mods when has_ctrl_or_meta mods -> `Unhandled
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
         Modal.open_ modal (Build_prompt { input = ""; preset = None });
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
         Monitor_state.request_server_info_refresh state;
         Modal.open_ modal Server_info;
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
                Info
                "Concurrency is already at minimum (-j 1)."
            else Monitor_state.enqueue_action state (Set_concurrency (concurrency - 1)));
         `Handled
       | `ASCII 'W', _ ->
         Monitor_state.request_workspaces_refresh state;
         Modal.open_ modal (Workspaces { selected = 0 });
         `Handled
       | `ASCII 'v', _ ->
         Monitor_state.enqueue_action
           state
           (Refresh_pending_promotions { notify_errors = false });
         Modal.open_ modal (Promotions { selected = 0; diff_preview = None });
         `Handled
       | `ASCII 'X', _ ->
         Modal.open_shutdown_confirm modal ~state;
         `Handled
       | `Escape, _ ->
         Monitor_state.clear_toast state;
         `Handled
       | _ -> `Unhandled)
  in
  Ui.zcat [ Ui.vcat [ status_bar; tab_bar; toast_ui; pane ]; modal_ui ]
  |> Ui.keyboard_area keyboard_handler
;;
