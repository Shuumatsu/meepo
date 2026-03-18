type t = { coordinator : Cores.Core_id.t; ticket : Slots.Ticket.t }

let create ~coordinator ticket = { coordinator; ticket }
let coordinator address = address.coordinator
let ticket address = address.ticket
let equal left right = Cores.Core_id.equal left.coordinator right.coordinator && Slots.Ticket.equal left.ticket right.ticket
