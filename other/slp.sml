type id = string

datatype binop = Plus | Minus | Times | Div

datatype stm = CompoundStm of stm * stm
	     | AssignStm of id * exp
	     | PrintStm of exp list

     and exp = IdExp of id
	     | NumExp of int
             | OpExp of exp * binop * exp
             | EseqExp of stm * exp
val prog = 
 CompoundStm(AssignStm("a",OpExp(NumExp 5, Plus, NumExp 3)),
  CompoundStm(AssignStm("b",
      EseqExp(PrintStm[IdExp"a",OpExp(IdExp"a", Minus,NumExp 1)],
           OpExp(NumExp 10, Times, IdExp"a"))),
   PrintStm[IdExp "b"]))


fun maxargs (CompoundStm (s1, s2)) : int = Int.max(maxargs s1, maxargs s2)
	| maxargs (AssignStm (_, exp)) : int = maxargsExp(exp)
	| maxargs (PrintStm (exps)) : int = List.foldl (fn (e, acc) => Int.max (acc, maxargsExp e)) (List.length exps) exps

and maxargsExp (OpExp (exp1, _, exp2)) = Int.max(maxargsExp exp1, maxargsExp exp2)
	| maxargsExp (EseqExp (stm, exp)) = Int.max(maxargs stm, maxargsExp exp)
	| maxargsExp _ = 0;


print (Int.toString (maxargs prog) ^ "\n");

type table = (id * int) list

fun interpStm (CompoundStm(s1, s2), t) : table = interpStm (s2, interpStm(s1, t))
	| interpStm (AssignStm(id, exp), t) =
		(case interpExp (exp, t) of
			(v, t1) => update(t1, id, v))
	| interpStm (PrintStm expList, t) =
	    let
		val t_ =
			List.foldl
				(fn (exp, t1) =>
					case interpExp (exp, t1) of
						(v, t2) => (print (Int.toString v ^ " "); t2))
				t
				expList
			in
				(print "\n"; t_)
			end


and interpExp (IdExp id, t) : int * table = (lookup(t, id), t)
	| interpExp (NumExp value, t) = (value, t)
	| interpExp (OpExp (exp1, binop, exp2), t) =
	  let
	    val (v1, t1) = interpExp(exp1, t)
	    val (v2, t2) = interpExp(exp2, t1)
	    val res = case binop of
	      Plus => v1 + v2
	    | Minus => v1 - v2
	    | Times => v1 * v2
	    | Div => v1 div v2 
          in
	    (res, t2)
	  end
	    
	| interpExp (EseqExp (stm, exp), t) = 
	  let 
	    val t1 = interpStm (stm, t)
          in
            interpExp (exp, t1)
          end

and interp(stm) : unit =
	(interpStm(stm, []); ())

and update (table, id, value) = (id, value) :: table

and lookup (t: table, x : id) : int =
	case t of
		[] => raise Fail ("Unbound ident: " ^ x)

	| (y, v) :: rest =>

		if y = x then v else lookup (rest, x);
interp prog
