(* Yuka.Router.with_query takes encoded pairs; the values of the redirects
   (alerts, ?key=&back=, ?changed=) are text and URLs, so they are encoded
   here. Unreserved characters, "/" and ":" stay as they are (RFC 3986
   allows both in a query). *)

let encode s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' | '/' | ':' -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b

let with_query path pairs = Yuka.Router.with_query path (List.map (fun (k, v) -> (encode k, encode v)) pairs)
