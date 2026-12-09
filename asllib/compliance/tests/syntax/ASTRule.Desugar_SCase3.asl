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

func test1() => integer
begin
    X = TRUE;
    case X of
        when TRUE where sideEffect() => return 10;
        when TRUE                    => return 20;
        otherwise                    => return 30;
    end;
end;

func test2() => integer
begin
    X = TRUE;
    case f(X) of
        when TRUE where sideEffect() => return 10;
        when TRUE                    => return 20;
        otherwise                    => return 30;
    end;
end;

func main() => integer
begin
    let res1 = test1();
    let res2 = test2();
    assert res1 == res2;
    return 0;
end;
