let rec sum i acc prev =
  if i = 0 then acc else sum (i - 1) (acc + i) i
in
print_int (sum 10 0 0)
