map;

fun length(L) = if (L=nil) then 0 else 1+length(tl(L));

(*double all*)

(* filter_even - fucnction that keeps only the even numbers in a list*)
(* fun gcd(L) = if  then else if then else ; *)
fun filter_even(L) = if L = [] then [] 
else if hd(L) mod 2 = 0 then hd(L)::filter_even(tl(L))
else filter_even(tl(L));

(*sum_list - function that sums the elements of a list*)
(*fun sum_list(L) = if L = [] then [] else *)

(*Pattern Matching*)
fun fact(0) = 1
| fact(n) = n * fact(n-1);

fun length(nil) = 0
  | length(h::t) = 1 + length(t);

fun concat([],L) = L
  | concat(h::t, L) = [h];

(*  | concat(h::t, L) = ;*)

fun f(x,y) = if x = 0 then nil else [y]::[y]::nil;


fun sum([],L) = L
  | sum(h::t, L) = [h];

datatype 'a BinaryTree = btempty | bt of 'a * 'a BinaryTree * 'a BinaryTree;

val T1 = bt(1,btempty, btempty);

val T2 = bt(2, bt(3, btempty, btempty), bt(4, btempty, btempty));