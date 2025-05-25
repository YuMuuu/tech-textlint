# Scala 3 による依存型の実装の試み

## 環境

```scala
ThisBuild / scalaVersion := "3.6.4"
scalacOptions ++= Seq("-language:experimental.dependent")
```

## 依存型とは

依存型とは値に依存する型（値によって変化する型）である。
依存型があると型の表現力が高くなり、定理証明支援系で行うような型での証明が行うことができる。
依存型をサポートしている言語には `idris2`, `coq`, `lean`、また Racket の言語拡張として `cur` や `pie` がある。

## Scalaで実装されている依存型

Scala には依存型と名のつくものに経路依存型や依存型関数などがある。また、リテラル型/リテラルベースシングルトン型（SIP-23）を指して依存型と呼ぶこともある。
但し `idris2` のように素直に依存型をサポートしているという状況ではない。
本記事では現状の Scala3 言語機能を利用し依存型の定義と実用的な利用ができるかを検証する。
また実装の比較の為に `idris2` のコードを記載する。

---

## `Lists With Length`

依存型で実装される標準的なデータ型として長さを持つ List 型があり、慣例的に Vector 型と呼ぶ。
ここでは実装の簡易さの為に内部実装は Tuple を利用する。

### Idrisでの定義

```idris
vec : (n : Nat ** Vect n Int)
vec = (2 ** [3, 4])
```

### Scalaでの定義

```scala
import scala.compiletime.ops.int.-
type Vec[R, N <: Int] = N match {
  case 0 => EmptyTuple
  case _ => R *: Vec[R, N - 1]
}
```

> NOTE: `TypeLambda`、コンパイル時オペレータなど Scala3 で追加された機能を利用しており楽しい

### 使用例

```scala
val v0: Vec[Int, 0] = EmptyTuple
val v1: Vec[Int, 1] = 1 *: EmptyTuple
val v2: Vec[Int, 2] = 1 *: 2 *: EmptyTuple
val v3: Vec[Int, 3] = Tuple3(1, 2, 3)
val v4: Vec[Int, 4] = (1, 2, 3, 4)
val vm1: Vec[Int, -1] = ??? //長さが0未満のVectorの値は作成できない
```

ただし上記の例は singleton types に対しての primitive operations を利用した依存型に過ぎず、全ての値を対象とする依存型を実現できることは示せていない。（他の言語でも依存型の限定的なサポートのみにとどまっているものは多いし、現状の Scala では本当の依存型をサポートするのは難しいと思う）

---

## Π型とΣ型

依存型にはΠ型とΣ型というものがある。

[https://ja.wikipedia.org/wiki/%E4%BE%9D%E5%AD%98%E5%9E%8B](https://ja.wikipedia.org/wiki/%E4%BE%9D%E5%AD%98%E5%9E%8B)

---

### Σ型とは二番目の型 `P` が一番目の型 `A` によって変化する Pair の型

#### Idrisでの定義

```idris
data DPair : (a : Type) -> (p : a -> Type) -> Type where
  MkDPair : {p : a -> Type} -> (x : a) -> p x -> DPair a p
```

#### Scalaでの定義

```scala
case class DPair[A, P[_ <: A], X <: A](x: X, px: P[X])
```

#### 使用例

```scala
type MyVecPair[X <: Int] = DPair[Int, [n <: Int] =>> Vec[Int, n], X]
val mvp0: MyVecPair[0] = DPair(0, EmptyTuple)
val mvp1: MyVecPair[1] = DPair(1, Tuple1(1))
val mvp2: MyVecPair[2] = DPair(2, (1, 2))
val mvp3: MyVecPair[3] = DPair(3, (1, 2, 3))
```

---

### Π型とは戻り値の型が引数の値に依存する型

```scala
type Pi[A, P[_ <: A]] = (x: A) => P[x.type]
```

#### 使用例

```scala
type VecBuilder = Pi[Int, [n <: Int] =>> Vec[Int, n]]
val buildVec: VecBuilder = (n: Int) => n match {
  case 0 => EmptyTuple.asInstanceOf[Vec[Int, n.type ]]
  case 1 => Tuple1(1).asInstanceOf[Vec[Int, n.type ]]
  case 2 => (1, 2).asInstanceOf[Vec[Int, n.type ]]
  case 3 => (1, 2, 3).asInstanceOf[Vec[Int, n.type ]]
}
```

---

## Vectorが定義できることによって、行列、テンソル積を要素数や次元数に依存して制約する型を定義することができる

### 行列の定義

```scala
type Matrix = (m: Int, n: Int) => Vec[Vec[Int, m.type], n.type]
```

### テンソル積の定義

```scala
// type Tensor2[T] = (m: Int, n: Int) => Matrix[T](m, n)
```

> 依存型がうまく利用できる例として本来は以下の例を紹介したかったが、コンパイラの未実装部分を呼び出してしまうようでコンパイルが通らなかった

```scala
// val t3x2: Tensor2[Int](3, 2) = Tuple2(Tuple3(1, 2, 3), Tuple3(4, 5, 6))
```

```scala
// type Tensor2[T] = (m: Int, n: Int) => Matrix[T](m, n)
// [error] 50 |  type Tensor2[T] = (m: Int, n: Int) => Matrix[T](m, n)
// [error]    |                                        ^^^^^^^^^^^^^^
// [error]    |                                        Not yet implemented: T(...)
```

[https://github.com/scala/scala3/blob/f4847cca6e10886e4ca3658b81fcf5797fe088d8/compiler/src/dotty/tools/dotc/typer/Typer.scala#L2563](https://github.com/scala/scala3/blob/f4847cca6e10886e4ca3658b81fcf5797fe088d8/compiler/src/dotty/tools/dotc/typer/Typer.scala#L2563)

---

## Scala3の依存型の構文レベルの実装

Scala3 には現時点では依存型の実装はない。
しかしテストケースに Deptype があるので依存型自体もそのうち Scala3 でネイティブに対応されそう。
但し SIP にも開発計画を探しても出てこないのでいつ実装されるのかは不明。

* [https://github.com/scala/scala3/blob/f4847cca6e10886e4ca3658b81fcf5797fe088d8/tests/neg/deptypes.scala#L4](https://github.com/scala/scala3/blob/f4847cca6e10886e4ca3658b81fcf5797fe088d8/tests/neg/deptypes.scala#L4)
* [https://github.com/scala/scala3/blob/f4847cca6e10886e4ca3658b81fcf5797fe088d8/compiler/src/dotty/tools/dotc/typer/Typer.scala#L2693](https://github.com/scala/scala3/blob/f4847cca6e10886e4ca3658b81fcf5797fe088d8/compiler/src/dotty/tools/dotc/typer/Typer.scala#L2693)


5 月 4 追記

TypedAppliedType は次の MR で実装されていた。

https://github.com/scala/scala3/pull/22543

TermLambdaType が実装されれば上記の Matrix や Tensor2 も利用可能になるはず。



## まとめ

Scala3 で導入された新しい機能を利用することによって `Vec`, `DPair`, `Pi` などの依存型をサポートする言語で利用できる型の作成と値をそれらの型で型付けることができた。
Vec では型引数で指定した添字の要素数しか要素が無い List 構造を作成し、値に依存した型の具体例を Scala 上で示すことができた。
行列やテンソル積など複雑な型は `TypedAppliedType` や `TermLambdaType` が未実装の影響で定義できなかった。
また Scala3 のテストコードに依存型をテストするコードがあるので将来的に依存型の構文レベルでの対応が進む可能性がある。

---

