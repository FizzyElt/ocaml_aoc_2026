let extend origin start len =
    origin ^ (CCString.sub origin start len |> CCString.rev)
;;

let solve seed start pwd_len =
    let rec loop str pos len =
        let curr_len = CCString.length str in
        if curr_len >= start + pwd_len then
          CCString.sub str (start - 1) pwd_len
        else (
          let next = extend str pos len in
          loop next (pos + 1) (len + 1)
        )
    in

    loop seed 0 1
;;

let res = solve "abcde" 60 8;;

print_endline res
