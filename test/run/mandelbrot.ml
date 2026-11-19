let size = 50 in
let rec print_char c = print_byte c in
let rec dbl f = f +. f in
let rec yloop y =
  if y >= size
  then ()
  else (
    let rec xloop x y =
      if x >= size
      then ()
      else (
        let cr = (dbl (float_of_int x) /. (float_of_int size)) -. 1.5 in
        let ci = (dbl (float_of_int y) /. (float_of_int size)) -. 1.0 in
        let rec iloop i zr zi zr2 zi2 cr ci =
          if i = 0
          then print_char 32 (* ' ' *)
          else (
            let tr = zr2 -. zi2 +. cr in
            let ti = (dbl zr *. zi) +. ci in
            let zr = tr in
            let zi = ti in
            let zr2 = zr *. zr in
            let zi2 = zi *. zi in
            if zr2 +. zi2 >. 2.0 *. 2.0
            then print_char 42 (* '*' *)
            else iloop (i - 1) zr zi zr2 zi2 cr ci)
        in
        iloop 1000 0.0 0.0 0.0 0.0 cr ci;
        xloop (x + 1) y)
    in
    xloop 0 y;
    print_char 10; (* '\n' *)
    yloop (y + 1))
in
yloop 0
