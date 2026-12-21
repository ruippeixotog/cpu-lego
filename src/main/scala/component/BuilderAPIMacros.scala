package component

import scala.annotation.StaticAnnotation
import scala.quoted.*

import component.BuilderAPI.*
import core.*

import BuilderAPIMacros.*

object BuilderAPIMacros {

  class NamedPort(owner: Option[String], name: String) extends Port {
    override def toString = owner.fold("")(_ + ".") + name
  }

  def newBus[N <: Int: Type](n: Expr[Int])(using Quotes): Expr[Bus[N]] =
    BuilderAPIMacros().newBus[N](n)

  /** [[BuilderAPI.newBus]]: choose the width type from the argument, then hand off to the plain `inline`
    * [[BuilderAPI.newBusOf]], which expands after typing so port naming is unchanged.
    */
  def newBusTyped(n: Expr[Int])(using Quotes): Expr[Bus[?]] = {
    import quotes.reflect.*

    val width = n.asTerm.tpe match {
      case ref: TermRef if ref.termSymbol.isDefDef => ref.widenTermRefByName
      case tpe => tpe
    }
    width.asType match { case '[w] => '{ newBusOf[w & Int]($n) } }
  }

  def newPort()(using Quotes): Expr[Port] =
    BuilderAPIMacros().newPort()

  def newSpec[A: Type](spec: Expr[Spec[A]])(using Quotes): Expr[A] =
    BuilderAPIMacros().newSpec(spec)
}

class BuilderAPIMacros()(using qctx: Quotes) {
  import qctx.reflect._

  def newBus[N <: Int: Type](n: Expr[Int]): Expr[Bus[N]] =
    registerNewPort('{ Bus.sized[N]($n)(Vector.tabulate($n)(idx => ${ newPort(Some('idx)) })) })(bus => '{ $bus.ports })

  def newPort(): Expr[Port] =
    registerNewPort(newPort(None))(identity)

  def newPort(idxExpr: Option[Expr[Int]]): Expr[Port] = {
    val portName = Expr(macroOwner.name)
    val portNameWithIdx = idxExpr.fold(portName)(lbl => '{ $portName + "[" + $lbl + "]" })

    val ownerExpr =
      Expr.summon[BuilderEnv] match {
        case Some(env) => '{ $env.componentName }
        case None => '{ None }
      }

    '{ new NamedPort($ownerExpr, $portNameWithIdx) }
  }

  def newSpec[A: Type](spec: Expr[Spec[A]]): Expr[A] = {
    val compName = Expr(macroOwner.name)

    def registerArgs(env: Expr[BuilderEnv]): Expr[Unit] = {
      val exprs = macroOwner.paramSymss.flatten.filter(_.isTerm).map { sym =>
        val ValDef(name, ttree, _) = sym.tree: @unchecked

        ttree match {
          case Annotated(ty, ann) if hasHiddenAnnotation(ann) => '{}
          case _ =>
            val dir = ttree match {
              case Annotated(ty, ann) if hasInoutAnnotation(ann) => '{ Direction.Inout }
              case _ => '{ Direction.Input }
            }
            ttree.tpe.asType match {
              // Doesn't work due to https://github.com/scala/scala3/issues/22773
              // case '[t @`hidden`] => '{}
              case '[t] => registerPorts(env, name, '{ Some($dir) }, Ref(sym).asExprOf[t])
            }
        }
      }
      Expr.block(exprs, '{})
    }

    val env = Expr.summon[BuilderEnv].getOrElse {
      report.errorAndAbort(s"could not find implicit for ${Type.show[BuilderEnv]}")
    }

    '{
      val (res, comp) = buildComponent(
        Some($compName), {
          val innerEnv = summon[BuilderEnv]
          val innerRes = $spec
          ${ registerArgs('innerEnv) }
          ${ registerPorts('innerEnv, "out", '{ Some(Direction.Output) }, 'innerRes) }
          innerRes
        }
      )
      $env.add($compName, comp)
      res
    }
  }

  // ---------

  private def owners: Iterator[Symbol] =
    Iterator.iterate(Symbol.spliceOwner)(_.owner)

  private lazy val macroOwner: Symbol =
    owners.find(!_.flags.is(Flags.Synthetic)).get

  def registerPorts[A: Type](
      env: Expr[BuilderEnv],
      name: String,
      dir: Expr[Option[Direction]],
      expr: Expr[A]
  ): Expr[Unit] = {
    expr match {
      case '{ $port: Port } =>
        '{ $env.register(${ Expr(name) }, $port, $dir) }
      case '{ $bus: Bus[?] } =>
        '{ $env.register(${ Expr(name) }, $bus.ports, $dir) }
      case '{ $p: Tuple } =>
        def registerTuple[B <: Tuple: Type](exprB: Expr[B], idx: Int): List[Expr[Unit]] = {
          exprB match {
            case '{ $p: EmptyTuple } => Nil
            case '{ $p: (t *: u) } =>
              registerPorts(env, s"${name}${idx}", dir, '{ $p.head }) :: registerTuple('{ $p.tail }, idx + 1)
          }
        }
        Expr.block(registerTuple(p, 1), '{})
      case '{ $obj: t } =>
        Expr.block(
          TypeRepr.of[t].typeSymbol.caseFields.map { sym =>
            val (field, ttree) = sym.tree match {
              case ValDef(field, ttree, _) => (field, ttree)
              case DefDef(field, _, ttree, _) => (field, ttree)
            }
            ttree.tpe.asType match {
              case '[t] => registerPorts(env, name + "_" + field, dir, Select(obj.asTerm, sym).asExprOf[t])
              case _ => '{}
            }
          },
          '{}
        )
    }
  }

  def registerNewPort[A: Type](portExpr: Expr[A])(raw: Expr[A] => Expr[Port | Ports]): Expr[A] = {
    val portName = Expr(macroOwner.name)

    Expr.summon[BuilderEnv] match {
      case Some(env) =>
        '{
          val p = $portExpr
          $env.register($portName, ${ raw('p) })
          p
        }
      case _ =>
        portExpr
    }
  }

  private def hasHiddenAnnotation(ann: Term): Boolean = {
    ann.asExpr match {
      case '{ new `hidden`() } => true
      case _ => false
    }
  }

  private def hasInoutAnnotation(ann: Term): Boolean = {
    ann.asExpr match {
      case '{ new `inout`() } => true
      case _ => false
    }
  }
}
