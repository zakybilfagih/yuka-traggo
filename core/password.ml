(* Traggo's user/password: bcrypt from golang.org/x/crypto, whose hashes
   are $2a$. Go uses its default cost 10 for a cost below 4. *)

let create ~strength pass =
  let count = if strength < 4 then 10 else strength in
  Bcrypt.string_of_hash (Bcrypt.hash ~count ~variant:Bcrypt.A pass)

let compare ~hash pass = try Bcrypt.verify pass (Bcrypt.hash_of_string hash) with _ -> false
