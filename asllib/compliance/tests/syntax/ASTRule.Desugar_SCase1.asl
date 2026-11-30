func main () => integer
begin
  var x : integer = ARBITRARY: integer;
  // The following case statement:
  case x of
    when 42 => x = 42;
    when <= 42 => x = 0;
    otherwise => x = 43;
  end;
  // can be desugared into the following statements:
  let discriminant_var = x;
  if discriminant_var IN {42} then
    x = 42;
  else
    if discriminant_var IN {<= 42} then x = 0; else x = 43; end;
  end;

  return x;
end;
