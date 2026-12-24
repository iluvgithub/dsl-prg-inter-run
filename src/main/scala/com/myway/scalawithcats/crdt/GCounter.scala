package com.myway.scalawithcats.crdt
import cats.instances.list.*
import cats.instances.map.*
import cats.kernel.CommutativeMonoid
import cats.syntax.foldable.*
import cats.syntax.semigroup.*

/*
Functional Programming Strategies Scala with Cats
 */
trait GCounter[F[_, _], K, V] {
  def increment(f: F[K, V])(k: K, v: V)(implicit m: CommutativeMonoid[V]): F[K, V]
  def merge(f1: F[K, V], f2: F[K, V])(implicit b: BoundedSemiLattice[V]): F[K, V]
  def total(f: F[K, V])(implicit m: CommutativeMonoid[V]): V
}

object GCounter:

  def apply[F[_, _], K, V](implicit counter: GCounter[F, K, V]): GCounter[F, K, V] = counter

  given mapGCounterInstance[K, V]: GCounter[Map, K, V] = new GCounter[Map, K, V]:
    def increment(map: Map[K, V])(key: K, value: V)(implicit m: CommutativeMonoid[V]): Map[K, V] =
      val total = map.getOrElse(key, m.empty) |+| value
      map + (key -> total)

    def merge(map1: Map[K, V], map2: Map[K, V])(implicit b: BoundedSemiLattice[V]): Map[K, V] =
      map1 |+| map2
    def total(map: Map[K, V])(implicit m: CommutativeMonoid[V]): V =
      map.values.toList.combineAll

  // def empty[F[_,_], K, V: CommutativeMonoid]: GCounter[F,K,V] = GCounter(Map.empty)

trait BoundedSemiLattice[A] extends CommutativeMonoid[A]:
  def combine(a1: A, a2: A): A
  def empty: A
