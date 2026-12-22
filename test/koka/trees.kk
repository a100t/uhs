type tree
  Leaf(n : int)
  Fork(left : tree, right : tree)

fun sum-tree(t : tree) : int
  match t
    Leaf(n) -> n
    Fork(l,r) -> sum-tree(l) + sum-tree(r)

fun main()
  val t = Fork(Leaf(21),Fork(Leaf(13),Leaf(8)))
  println(sum-tree(t))
