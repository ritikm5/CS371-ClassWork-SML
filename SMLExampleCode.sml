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


val three = 3;
val five = 3 + 2;
val eight = three + five;

val sampleReal = Math.sqrt 2.0;
val sampleBool1 = not true;
val sampleBool2 = true andalso false;
val sampleBool3 = true orelse false;

fun f (x : real, y : real) = x * x + y + 1.5;
fun double (x : int) = 2 * x;

fun max3 (x : int, y : int, z : int) =
    if x > y andalso x > z then x
    else if y > z then y
    else z;


fun factorial 0 = 1
  | factorial n = n * factorial (n - 1);

fun gcd (m : int, n : int) =
    if m = n then n
    else if m > n then gcd (m - n, n)
    else gcd (m, n - m);


val t1 = (1, 2, 3);
val t2 = (4, (5.0, 6));
val t3 = (7, 8.0, "nine");

val tupleExample1 = #1 t1;
val tupleExample2 = #2 t2;
val tupleExample3 = #2 (#2 t2);
val tupleExample4 = #3 t3;


val intListExample = [1, 2, 3];
val boolListExample = [true, false, true];
val nestedListExample = [[1, 2, 3], [4, 5], [6]];
val emptyIntList : int list = [];
val headExample = hd [1, 2, 3];
val tailExample = tl [1, 2, 3];
val consExample = 1 :: [2, 3];
val appendExample = [1, 2] @ [3, 4];

fun concat ([], ys) = ys
  | concat (x :: xs, ys) = x :: concat (xs, ys);

fun listLength [] = 0
  | listLength (_ :: xs) = 1 + listLength xs;

fun doubleall [] = []
  | doubleall (x :: xs) = (2 * x) :: doubleall xs;

fun reverse [] = []
  | reverse (x :: xs) = reverse xs @ [x];

fun reverse1 [] = []
  | reverse1 (x :: xs) = reverse1 xs @ [x];

fun apply (f, []) = []
  | apply (f, x :: xs) = f x :: apply (f, xs);

fun square (x : int) = x * x;
fun exp1 x 0 = 1
  | exp1 x y = x * exp1 x (y - 1);


fun assertTrue (description, condition) =
    if condition then print ("PASS: " ^ description ^ "\\n")
    else raise Fail ("FAILED: " ^ description);

fun testCase1 () =
    (assertTrue ("double", double 222 = 444);
     assertTrue ("max3", max3 (3, 2, 2) = 3);
     assertTrue ("factorial", factorial 5 = 120);
     assertTrue ("gcd", gcd (12, 30) = 6));

fun testCase2 () =
    (assertTrue ("concat", concat ([1, 2], [3, 4, 5]) = [1, 2, 3, 4, 5]);
     assertTrue ("listLength", listLength [1, 2, 3] = 3);
     assertTrue ("doubleall", doubleall [1, 3, 5, 7] = [2, 6, 10, 14]);
     assertTrue ("reverse", reverse [1, 2, 3] = [3, 2, 1]);
     assertTrue ("apply square", apply (square, [2, 3, 4]) = [4, 9, 16]));


val _ = print "\\n--- Test Case 1: Basic functions and recursion ---\\n";
val _ = testCase1 ();
val _ = print "\\n--- Test Case 2: List and higher-order functions ---\\n";
val _ = testCase2 ();
val _ = print "\\n--- Test Case 3: Datatypes and binary trees ---\\n";
