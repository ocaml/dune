type 'a t = 'a Decl.Caller.Poll.t

let of_procedure = Decl.Both.Poll.caller
let poll = Decl.Caller.Poll.poll
let poll_cancel = Decl.Caller.Poll.cancel
