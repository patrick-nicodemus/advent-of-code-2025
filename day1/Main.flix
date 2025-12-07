enum Turn {
    case L(Int32)
    case R(Int32)
}

def string_process (al : List[String]) : Result[String, List[Turn]] = {
    def f(s : String) : Result[String,Int32] = s |> String.drop(1) |> Int32.fromString |> Option.toOk("Substring after first char not parsed as Int32");
    def h (a: String) : Result[String,Turn] = match String.charAt(0,a) {
            case 'L' => Result.map(Turn.L,f(a))
            case 'R' => Result.map(Turn.R,f(a))
            case _ => Err("String did not start with L or R.")
        };
    Result.traverse(h, al)
}

def test() : (Int32,Turn) \ Random = {
    let pos = Random.randomInt32();
    let lr = Random.randomBool();
    let r = Random.randomInt32();
    if (lr) (pos,Turn.L(r)) else (pos,Turn.R(r))
}

def ugly_slow_check(pos: Int32, turn : Turn) : Int32 = {
    match turn {
        case Turn.L(n) => 
            if (n < pos) 0 else (
                1 + Int32.abs((n-pos)/100)
            )
        case Turn.R(n) => 
            // if (n + pos < 100) 0 else (
                Int32.abs((n+pos)/100)

            // )
    }
}

// returns (newpos, zeroes)
// returns the number of times we hit zero, exclusive of pos but inclusive of newpos
def zeroes(turn : Turn, pos : Int32) : (Int32, Int32) = {
    match turn {
        case Turn.L(n) =>
            let zero_count = if (pos == 0) n/100 else if (n < pos) 0 else 1 + (n-pos)/100;
            let newpos = Int32.modulo(pos - n, 100);
            (newpos,zero_count)
        case Turn.R(n) => 
            let newpos = Int32.modulo(pos + n, 100);
            let q = ((pos + n))/100;
            (newpos,q)
    }
}

def count(lt : List[Turn]) : Int32 = {
    def k(x : Int32, acc_zeros: Int32) : (Int32, Int32) = { let new_pos = Int32.modulo(x,100); (new_pos, if (new_pos == 0) (acc_zeros + 1) else acc_zeros) };
    def ct_helper(ll : List[Turn] , acc_pos: Int32, acc_zeros : Int32) : Int32 = match ll {
        case Turn.L(n) :: tl => let (new_pos, new_acc_zeros) = k(acc_pos - n, acc_zeros); ct_helper(tl,new_pos, new_acc_zeros)
        case Turn.R(n) :: tl => let (new_pos, new_acc_zeros) = k(acc_pos + n, acc_zeros); ct_helper(tl,new_pos, new_acc_zeros)
        case Nil => acc_zeros
    };
    ct_helper(lt,50,0)
}

def count_v2(lt : List[Turn]) : Int32 = {
    def update(s : (Int32,Int32)) : Turn -> (Int32, Int32) = {
        let (current_pos, acc_zeros) = s;
        (turn -> let (new_pos, local_zeroes) = zeroes(turn, current_pos); (new_pos, acc_zeros+local_zeroes))
    };
    let (_final_pos, all_zeroes) = List.foldLeft(update, (50,0), lt);
    all_zeroes
}

def main() : Unit \ IO =
    let lines = run { FileRead.readLines("/home/patrick/code/flix/aoc2025/day1/input.txt") } with FileRead.runWithIO;
    let output : String = match lines {
        case Ok(strlines) => match string_process(strlines) {
            case Ok(turns) => "${count_v2(turns)}"
            case Err(s) => s
        }
        case Err(e) => "${e}"
    };
    println(output)