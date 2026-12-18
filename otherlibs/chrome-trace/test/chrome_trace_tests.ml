open Stdune

let%expect_test _ =
  let module Event = Chrome_trace.Event in
  let module Id = Chrome_trace.Id in
  let module Timestamp = Event.Timestamp in
  let events =
    [ Event.complete
        ~dur:(Timestamp.of_float_seconds 1.)
        ~args:[ "foo", `String "bar" ]
        (Event.common_fields ~ts:(Timestamp.of_float_seconds 0.5) ~name:"foo" ())
    ; Event.counter
        (Event.common_fields ~ts:(Timestamp.of_float_seconds 0.5) ~name:"cnt" ())
        [ "bar", `Int 250 ]
    ; Event.async
        (Id.create (`String "foo"))
        Event.Start
        (Event.common_fields ~ts:(Timestamp.of_float_seconds 0.5) ~name:"async" ())
        ~args:[ "foo", `Int 100 ]
    ]
  in
  List.iter events ~f:(fun event ->
    Chrome_trace.Event.to_json event |> Json.to_string |> print_endline);
  [%expect
    {|
    {"args":{"foo":"bar"},"ph":"X","dur":1000000,"name":"foo","cat":"","ts":500000,"pid":0,"tid":0}
    {"ph":"C","args":{"bar":250},"name":"cnt","cat":"","ts":500000,"pid":0,"tid":0}
    {"args":{"foo":100},"ph":"b","id":"foo","name":"async","cat":"","ts":500000,"pid":0,"tid":0}
    |}]
;;

let%expect_test "duration, object, and metadata events" =
  let module Event = Chrome_trace.Event in
  let module Id = Chrome_trace.Id in
  let module Timestamp = Event.Timestamp in
  let ts = Timestamp.of_float_seconds 0.5 in
  let id = Id.create (`Int 7) in
  let events =
    [ Event.duration_start
        ~id
        ~args:[ "k", `String "v" ]
        (Event.common_fields ~ts ~name:"dur" ())
    ; Event.duration_end ~pid:1 ~tid:2 ~ts:(Timestamp.of_float_seconds 1.5) ()
    ; Event.object_ ~scope:"g" id Event.New (Event.common_fields ~ts ~name:"obj" ())
    ; Event.object_
        id
        (Event.Snapshot { cat = Some [ "a"; "b" ]; args = [ "n", `Int 1 ] })
        (Event.common_fields ~ts ~name:"obj" ())
    ; Event.object_ id Event.Destroy (Event.common_fields ~ts ~name:"obj" ())
    ; Event.metadata (Event.Process_name { pid = 1; name = "dune" })
    ; Event.metadata (Event.Process_labels { pid = 1; labels = "main" })
    ; Event.metadata (Event.Thread_name { tid = 2; pid = 1; name = "worker" })
    ; Event.metadata (Event.Process_sort_index { pid = 1; sort_index = 10 })
    ; Event.metadata (Event.Thread_sort_index { pid = 1; tid = 2; sort_index = 20 })
    ]
  in
  List.iter events ~f:(fun event ->
    Event.to_json event |> Json.to_string |> print_endline);
  [%expect
    {|
    {"id":7,"args":{"k":"v"},"ph":"B","name":"dur","cat":"","ts":500000,"pid":0,"tid":0}
    {"tid":2,"pid":1,"ts":1500000,"ph":"E"}
    {"scope":"g","ph":"N","id":7,"name":"obj","cat":"","ts":500000,"pid":0,"tid":0}
    {"args":{"snapshot":{"cat":"a,b","n":1}},"ph":"O","id":7,"name":"obj","cat":"","ts":500000,"pid":0,"tid":0}
    {"ph":"D","id":7,"name":"obj","cat":"","ts":500000,"pid":0,"tid":0}
    {"ph":"M","args":{"name":"dune"},"name":"process_name","pid":1}
    {"ph":"M","args":{"labels":"main"},"name":"process_labels","pid":1}
    {"ph":"M","tid":2,"args":{"name":"worker"},"name":"thread_name","pid":1}
    {"ph":"M","args":{"sort_index":10},"name":"process_sort_index","pid":1}
    {"ph":"M","tid":2,"args":{"sort_index":20},"name":"thread_sort_index","pid":1}
    |}]
;;
