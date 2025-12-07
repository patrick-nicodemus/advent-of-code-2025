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

def count(lt : List[Turn]) : Int32 = {
    def k(x : Int32, acc_zeros: Int32) : (Int32, Int32) = { let new_pos = Int32.modulo(x,100); (new_pos, if (new_pos == 0) (acc_zeros + 1) else acc_zeros) };
    def ct_helper(ll : List[Turn] , acc_pos: Int32, acc_zeros : Int32) : Int32 = match ll {
        case Turn.L(n) :: tl => let (new_pos, new_acc_zeros) = k(acc_pos - n, acc_zeros); ct_helper(tl,new_pos, new_acc_zeros)
        case Turn.R(n) :: tl => let (new_pos, new_acc_zeros) = k(acc_pos + n, acc_zeros); ct_helper(tl,new_pos, new_acc_zeros)
        case Nil => acc_zeros
    };
    ct_helper(lt,50,0)
}

def main() : Unit \ IO =
    let lines = run { FileRead.readLines("/home/patrick/code/flix/AoC/input") } with FileRead.runWithIO;
    let output : String = match lines {
        case Ok(strlines) => match string_process(strlines) {
            case Ok(turns) => "${count(turns)}"
            case Err(s) => s
        }
        case Err(e) => "${e}"
    };
    println(output)