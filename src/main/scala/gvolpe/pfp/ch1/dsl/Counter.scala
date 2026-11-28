package gvolpe.pfp.ch1.dsl
trait Counter[F[_]] {
  def incr: F[Unit]
  def get: F[Int]
}
