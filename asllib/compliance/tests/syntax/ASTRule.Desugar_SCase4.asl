var X = TRUE;

func sideEffect() => boolean
begin
    X = FALSE;
    return FALSE;
end;

func f(x: boolean) => boolean
begin
    return x;
end;

func test() => integer
begin
    case X of
        when TRUE where sideEffect() => return 10;
        when TRUE where !X           => return 20;
    end;
end;

func main() => integer
begin
    let res = test();
    assert res == 20;
    return 0;
end;
