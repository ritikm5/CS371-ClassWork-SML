(* SML examples consolidated from SMLslides.pdf.
   The slides contain a few incomplete/OCR-damaged fragments; those are
   reconstructed as valid Standard ML while preserving the intended examples.
   Run with Standard ML of New Jersey (sml) or another SML implementation. *)

(* --------------------------------------------------------------- *)
(* 1. Basic expressions, values, and simple functions                *)
(* --------------------------------------------------------------- *)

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

(* --------------------------------------------------------------- *)
(* 2. Recursion                                                      *)
(* --------------------------------------------------------------- *)

fun factorial 0 = 1
  | factorial n = n * factorial (n - 1);

(* Euclid's subtraction algorithm, as in the slides.
   Inputs are expected to be positive integers. *)
fun gcd (m : int, n : int) =
    if m = n then n
    else if m > n then gcd (m - n, n)
    else gcd (m, n - m);

(* --------------------------------------------------------------- *)
(* 3. Tuples                                                         *)
(* --------------------------------------------------------------- *)

val t1 = (1, 2, 3);
val t2 = (4, (5.0, 6));
val t3 = (7, 8.0, "nine");

val tupleExample1 = #1 t1;
val tupleExample2 = #2 t2;
val tupleExample3 = #2 (#2 t2);
val tupleExample4 = #3 t3;

(* --------------------------------------------------------------- *)
(* 4. Lists and list operations                                      *)
(* --------------------------------------------------------------- *)

val intListExample = [1, 2, 3];
val boolListExample = [true, false, true];
val nestedListExample = [[1, 2, 3], [4, 5], [6]];
val emptyIntList : int list = [];
val headExample = hd [1, 2, 3];
val tailExample = tl [1, 2, 3];
val consExample = 1 :: [2, 3];
val appendExample = [1, 2] @ [3, 4];

(* Recursive list concatenation, length, element doubling, and reverse. *)
fun concat ([], ys) = ys
  | concat (x :: xs, ys) = x :: concat (xs, ys);

fun listLength [] = 0
  | listLength (_ :: xs) = 1 + listLength xs;

fun doubleall [] = []
  | doubleall (x :: xs) = (2 * x) :: doubleall xs;

fun reverse [] = []
  | reverse (x :: xs) = reverse xs @ [x];

(* Pattern-matching version of reverse from the slides. *)
fun reverse1 [] = []
  | reverse1 (x :: xs) = reverse1 xs @ [x];

(* --------------------------------------------------------------- *)
(* 5. Higher-order and curried functions                              *)
(* --------------------------------------------------------------- *)

fun apply (f, []) = []
  | apply (f, x :: xs) = f x :: apply (f, xs);

fun square (x : int) = x * x;

(* Curried exponentiation: exp1 x y computes x raised to y.
   As in the slides, y is expected to be a nonnegative integer. *)
fun exp1 x 0 = 1
  | exp1 x y = x * exp1 x (y - 1);

(* --------------------------------------------------------------- *)
(* 6. User-defined recursive datatype: natural numbers                 *)
(* --------------------------------------------------------------- *)

datatype Nat = Zero | Suc of Nat;

fun plus n Zero = n
  | plus n (Suc p) = Suc (plus n p);

fun times n Zero = Zero
  | times n (Suc p) = plus (times n p) n;

fun natint Zero = 0
  | natint (Suc n) = natint n + 1;

(* Converts nonnegative integers to Nat. *)
fun intnat 0 = Zero
  | intnat n = Suc (intnat (n - 1));

(* --------------------------------------------------------------- *)
(* 7. Binary trees, lookup, and traversals                             *)
(* --------------------------------------------------------------- *)

datatype 'a BinaryTree =
    btempty
  | bt of 'a * 'a BinaryTree * 'a BinaryTree;

fun leftSubtree btempty = btempty
  | leftSubtree (bt (_, left, _)) = left;

fun rightSubtree btempty = btempty
  | rightSubtree (bt (_, _, right)) = right;

exception LabelOfEmptyTree;

fun label btempty = raise LabelOfEmptyTree
  | label (bt (value, _, _)) = value;

(* Binary-search-tree lookup; tree values are assumed to obey BST order. *)
fun lookup (btempty, _) = false
  | lookup (bt (root : int, left, right), x : int) =
      if x = root then true
      else if x <= root then lookup (left, x)
      else lookup (right, x);

fun inorder btempty = []
  | inorder (bt (root, left, right)) =
      inorder left @ (root :: inorder right);

fun preorder btempty = []
  | preorder (bt (root, left, right)) =
      root :: (preorder left @ preorder right);

fun postorder btempty = []
  | postorder (bt (root, left, right)) =
      (postorder left @ postorder right) @ [root];

(* Sample binary trees from the slides. *)
val Tree =
    bt (2, btempty,
        bt (3, btempty,
            bt (7,
                bt (6,
                    bt (5, btempty, btempty),
                    btempty),
                bt (8, btempty, btempty)));

val Tree1 = bt (3, btempty, btempty);
val Tree2 = bt (5, bt (1, btempty, btempty), btempty);
val Tree3 = bt (7, bt (4, btempty, btempty),
                    bt (12, btempty, btempty));

(* Expression tree shown in the slides. *)
val Expression =
    bt ("+",
        bt ("*",
            bt ("+",
                bt ("2", btempty, btempty),
                bt ("5", btempty, btempty)),
            bt ("*",
                bt ("3", btempty, btempty),
                bt ("4", btempty, btempty))),
        bt ("*",
            bt ("1", btempty, btempty),
            bt ("6", btempty, btempty)));

(* Another expression tree from the slides. *)
val Tree4 =
    bt ("*",
        bt ("/",
            bt ("-",
                bt ("7", btempty, btempty),
                bt ("a", btempty, btempty)),
            bt ("5", btempty, btempty)),
        bt ("exp",
            bt ("+",
                bt ("a", btempty, btempty),
                bt ("b", btempty, btempty)),
            bt ("3", btempty, btempty)));

(* --------------------------------------------------------------- *)
(* 8. Three grouped test cases                                         *)
(* --------------------------------------------------------------- *)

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

fun testCase3 () =
    (assertTrue ("Nat to int", natint (Suc (Suc (Suc Zero))) = 3);
     assertTrue ("int to Nat", natint (intnat 3) = 3);
     assertTrue ("tree lookup present", lookup (Tree, 6));
     assertTrue ("tree lookup absent", not (lookup (Tree, 1)));
     assertTrue ("inorder expression",
                 inorder Expression =
                 ["2", "+", "5", "*", "3", "*", "4", "+", "1", "*", "6"]));

val _ = print "\\n--- Test Case 1: Basic functions and recursion ---\\n";
val _ = testCase1 ();
val _ = print "\\n--- Test Case 2: List and higher-order functions ---\\n";
val _ = testCase2 ();
val _ = print "\\n--- Test Case 3: Datatypes and binary trees ---\\n";
val _ = testCase3 ();
val _ = print "\\nAll three test cases passed.\\n";
