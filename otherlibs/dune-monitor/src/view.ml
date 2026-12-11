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

module Diagnostics_view = struct
  module Diagnostic = Dune_rpc.Private.Diagnostic

  module Diagnostic_id_key = struct
    include Diagnostic.Id

    let to_dyn t = Dyn.int (Diagnostic.Id.hash t)
  end

  module Diagnostic_id_set = Set.Make (Diagnostic_id_key) (Map.Make (Diagnostic_id_key))

  module Collapse_state = struct
    type t =
      { default_hidden : bool
      ; overrides : Diagnostic_id_set.t
      }

    let empty = { default_hidden = false; overrides = Diagnostic_id_set.empty }

    let is_hidden t id =
      if Diagnostic_id_set.mem t.overrides id
      then not t.default_hidden
      else t.default_hidden
    ;;

    let toggle_one t id =
      let overrides =
        if Diagnostic_id_set.mem t.overrides id
        then Diagnostic_id_set.remove t.overrides id
        else Diagnostic_id_set.add t.overrides id
      in
      { t with overrides }
    ;;

    let toggle_all t =
      { default_hidden = not t.default_hidden; overrides = Diagnostic_id_set.empty }
    ;;

    let prune t active_ids =
      if Diagnostic_id_set.is_empty t.overrides
      then t
      else { t with overrides = Diagnostic_id_set.inter t.overrides active_ids }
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

  let make ~state ~term_size =
    let collapse = ref Collapse_state.empty in
    let collapse_version = Lwd.var 0 in
    let update_collapse f =
      collapse := f !collapse;
      Lwd.set collapse_version (Lwd.peek collapse_version + 1)
    in
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let message_images =
      let+ diags = Monitor_state.diagnostics state
      and+ w, _ = term_size in
      let active_ids =
        List.fold_left
          diags
          ~init:Diagnostic_id_set.empty
          ~f:(fun acc (d : Diagnostic.t) -> Diagnostic_id_set.add acc d.id)
      in
      collapse := Collapse_state.prune !collapse active_ids;
      let w = max 20 w in
      List.map diags ~f:(fun diag ->
        let msg = Diagnostic.to_user_message diag in
        diag.id, Drawing.pp_to_image ~w (User_message.pp msg))
    in
    let image =
      let+ messages = message_images
      and+ _ = Lwd.get collapse_version
      and+ t_width, _ = term_size in
      let collapse_state = !collapse in
      match messages with
      | [] -> Ui.atom (I.string dim_attr "No diagnostics.")
      | messages ->
        let total = List.length messages in
        let max_w =
          List.fold_left
            messages
            ~init:(max 1 (t_width - 1))
            ~f:(fun acc (_, img) -> max acc (I.width img))
          |> max t_width
        in
        let rendered =
          List.mapi messages ~f:(fun index (id, msg) ->
            let is_hidden = Collapse_state.is_hidden collapse_state id in
            let status =
              I.hcat
                [ I.uchar divider_attr (Uchar.of_char '[') 1 1
                ; I.string user_feedback_attr (string_of_int (index + 1))
                ; I.string divider_attr "/"
                ; I.string user_feedback_attr (string_of_int total)
                ; I.uchar divider_attr (Uchar.of_char ']') 1 1
                ]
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
            let mouse_handler ~x ~y = function
              | `Left when 0 <= x && x < 3 && y = 0 ->
                update_collapse (fun c -> Collapse_state.toggle_one c id);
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
                         (toggle_indicator <|> status <|> synopsis)
                     ; Drawing.horizontal_rule ~w:max_w ~attr:divider_attr
                     ]
              |> Ui.mouse_area mouse_handler
            in
            if is_hidden then header else Ui.vcat [ header; Ui.atom msg ])
        in
        Ui.vcat
          (rendered @ [ Ui.atom @@ Drawing.horizontal_rule ~w:max_w ~attr:helper_attr ])
    in
    let+ sb = Scrollbox.make scrollbox_state image in
    let keyboard_handler key =
      match key with
      | `ASCII 'm', _ ->
        update_collapse Collapse_state.toggle_all;
        `Handled
      | key -> scroll_keyboard_handler sb key
    in
    sb.ui |> Ui.keyboard_area keyboard_handler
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

  let make ~state ~term_size =
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let content =
      let+ jobs = Monitor_state.jobs state
      and+ now = Monitor_state.now state
      and+ w, _ = term_size in
      match jobs with
      | [] -> Ui.atom (I.string dim_attr "No running jobs.")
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
        let rule = Drawing.horizontal_rule ~attr:dim_attr ~w:(max 40 w) in
        let rows =
          List.map jobs ~f:(fun job ->
            let pid = Dune_rpc.Private.Job.pid job in
            let elapsed = Float.max 0.0 (now -. Dune_rpc.Private.Job.started_at job) in
            let elapsed_str = Printf.sprintf "%.1fs" elapsed in
            let desc = pp_to_single_line (Dune_rpc.Private.Job.description job) in
            I.hcat
              [ I.string user_feedback_attr (Printf.sprintf "%-8d " pid)
              ; I.string ok_attr (Printf.sprintf "%-9s " elapsed_str)
              ; I.string A.empty desc
              ])
        in
        Ui.atom (I.vcat (header :: rule :: rows))
    in
    let+ sb = Scrollbox.make scrollbox_state content in
    sb.ui |> Ui.keyboard_area (scroll_keyboard_handler sb)
  ;;
end

module Trace_view = struct
  let attr_of_event (ev : Trace_event.t) =
    match ev.kind with
    | Process_finish { exit_code; error; _ } when exit_code <> 0 || Option.is_some error
      -> error_attr
    | Process_finish _ | Process_start _ -> user_feedback_attr
    | Build_finish { outcome = Some "failure"; _ } -> error_attr
    | Build_start _ | Build_finish _ -> ok_attr
    | Cache { hit = true; _ } -> ok_attr
    | Cache { hit = false; _ } -> helper_attr
    | Gc _ -> A.(fg magenta)
    | Config_exit -> divider_attr
    | Generic _ -> A.empty
  ;;

  let make ~state ~term_size =
    let scrollbox_state = Lwd.var Scrollbox.State.init in
    let header =
      let+ summary = Monitor_state.trace_summary state
      and+ w, _ = term_size in
      let path_str =
        Option.value summary.trace_path ~default:"<none>" |> Drawing.sanitize_string
      in
      let heap_str =
        match summary.last_heap_words with
        | None -> ""
        | Some words ->
          let mb =
            float_of_int words *. float_of_int (Sys.word_size / 8) /. (1024.0 *. 1024.0)
          in
          Printf.sprintf " | Heap: %.1fMB" mb
      in
      let line =
        Printf.sprintf
          "Trace: %s | Events: %d | Cache: %d hits / %d misses%s"
          path_str
          summary.total_events
          summary.cache_hits
          summary.cache_misses
          heap_str
      in
      Ui.atom
        (I.vcat
           [ I.string helper_attr line
           ; Drawing.horizontal_rule ~attr:dim_attr ~w:(max 40 w)
           ])
    in
    let content =
      let+ events = Monitor_state.trace_events state in
      match events with
      | [] -> Ui.atom (I.string dim_attr "Waiting for trace events...")
      | events ->
        let rows =
          List.map events ~f:(fun ev ->
            I.string (attr_of_event ev) (Drawing.sanitize_string (Trace_event.summary ev)))
        in
        Ui.atom (I.vcat rows)
    in
    let+ header = header
    and+ sb = Scrollbox.make scrollbox_state content in
    Ui.vcat [ header; sb.ui ] |> Ui.keyboard_area (scroll_keyboard_handler sb)
  ;;
end

let tab_bar ~state ~term_size =
  let+ active = Monitor_state.active_tab state
  and+ diags = Monitor_state.diagnostics state
  and+ jobs = Monitor_state.jobs state
  and+ summary = Monitor_state.trace_summary state
  and+ w, _ = term_size in
  let make_tab idx tab count =
    let is_active = Monitor_state.Tab.equal active tab in
    let attr = if is_active then active_tab_attr else inactive_tab_attr in
    let text = Printf.sprintf " [%d] %s (%d) " idx (Monitor_state.Tab.label tab) count in
    Button.of_
      (Ui.atom (I.string attr text))
      (fun () -> Monitor_state.set_active_tab state tab)
  in
  let tabs =
    Ui.hcat
      [ make_tab 1 Diagnostics (List.length diags)
      ; Ui.space 1 1
      ; make_tab 2 Jobs (List.length jobs)
      ; Ui.space 1 1
      ; make_tab 3 Trace summary.total_events
      ]
  in
  Ui.vcat [ tabs; Ui.atom (Drawing.horizontal_rule ~attr:dim_attr ~w:(max 1 w)) ]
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
  let+ w, _ = term_size
  and+ pp = Monitor_state.status_pp state in
  let width = max 1 w in
  let status = Drawing.pp_to_image ~w:width pp in
  let status =
    I.hcat [ I.char helper_attr ' ' 1 1; status; I.char helper_attr ' ' 1 1 ]
  in
  Ui.zcat
    [ Ui.atom
      @@ I.zcat
           [ Drawing.hsnap_or_leave ~width status
           ; Drawing.horizontal_rule ~attr:helper_attr ~w:width
           ]
    ; help_button
    ]
;;

let document ~state ~term_size ~on_quit =
  let { Help_box.ui = help_box; toggle = toggle_help } =
    let help_screen_lines =
      [ "Press 'q' to quit"
      ; "Press '?' to toggle this screen"
      ; "Press '1' / '2' / '3' or Tab to switch panes"
      ; "Navigate: arrows/hjkl, PgUp/PgDn, g/G or Home/End, mouse"
      ; "Press 'm' to expand / collapse all diagnostics"
      ]
    in
    Help_box.make ~helper_attr ~divider_attr ~help_screen_lines ~term_size
  in
  let diagnostics_view = Diagnostics_view.make ~state ~term_size in
  let jobs_view = Jobs_view.make ~state ~term_size in
  let trace_view = Trace_view.make ~state ~term_size in
  let active_pane =
    let* tab = Monitor_state.active_tab state in
    match tab with
    | Diagnostics -> diagnostics_view
    | Jobs -> jobs_view
    | Trace -> trace_view
  in
  let+ help_ui = help_box
  and+ status_bar = status_bar ~state ~term_size ~toggle_help
  and+ tab_bar = tab_bar ~state ~term_size
  and+ pane = active_pane in
  let keyboard_handler = function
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
    | `Tab, _ ->
      Monitor_state.next_tab state;
      `Handled
    | _ -> `Unhandled
  in
  Ui.zcat [ Ui.vcat [ status_bar; tab_bar; pane ]; help_ui ]
  |> Ui.keyboard_area keyboard_handler
;;
