package scala.scalanative
package codegen

import scala.collection.mutable

import nir.*

private[codegen] object PyRefCounting {

  // One token represents one owned Python reference.
  // A local has at most one token in this simple ownership model.
  final case class Token(id: Int)

  final case class ProgramPoint(
      block: Local,
      instructionIndex: Int
  )

  // Include the instruction position in the edge identity. A block can
  // have multiple throwing instructions that unwind to the same handler.
  final case class EdgePoint(
      point: ProgramPoint,
      target: Local,
      next: Next
  )

  sealed trait Action

  object Action {
    final case class IncRef(
        value: Val,
        token: Token,
        msg: String
    ) extends Action

    final case class DecRef(
        value: Val,
        token: Token,
        msg: String
    ) extends Action

    // Ownership leaves this method. The caller/runtime becomes responsible.
    final case class Transfer(
        value: Val,
        token: Token,
        msg: String
    ) extends Action
  }

  sealed trait DefinitionOwnership

  object DefinitionOwnership {
    case object OwnedResult extends DefinitionOwnership
    case object BorrowedResult extends DefinitionOwnership
    case object NotManaged extends DefinitionOwnership
  }

  final case class MethodPlan(
      definitions: Map[Local, DefinitionOwnership],
      tokens: Map[Local, Token],
      parameters: Set[Local],

      // Immediately before/after an original instruction.
      before: Map[ProgramPoint, Seq[Action]],
      after: Map[ProgramPoint, Seq[Action]],

      // Method return and exceptional control flow.
      onReturn: Map[ProgramPoint, Seq[Action]],
      onUnwind: Map[ProgramPoint, Seq[Action]],

      // Normal CFG edges, including branch-specific cleanup.
      onEdge: Map[EdgePoint, Seq[Action]]
  )

  final case class Plans(
      methods: Map[Global.Member, MethodPlan]
  )

  def analyze(defns: Seq[Defn]): Plans = {
    val methods = defns.collect {
      case defn: Defn.Define =>
        defn.name -> analyzeMethod(defn)
    }.toMap

    Plans(methods)
  }

  private val PtrClass = Global.Top("scala.scalanative.unsafe.Ptr")

  def isManaged(ty: Type): Boolean = {
    if (ty == Type.Unit || ty == Type.Ptr) {
      return false
    }

    ty match {
      case Type.Ref(name, _, _) => {
        !name.id.endsWith("$")
      }
      case t: Type.RefKind => {
        if (t.className == PtrClass) {
          return false
        }
        if (t.className.id.endsWith("$")) {
          return false
        }
        true
      }
      case _ => false
    }
  }

  private val RefCountOneAllocators: Set[String] = Set(
    "scalanative_GC_alloc",
    "scalanative_GC_alloc_array",
    "scalanative_GC_alloc_large",
    "scalanative_GC_alloc_small"
  )

  private def isRefCountOneAllocator(callee: Val): Boolean =
    callee match {
      case Val.Global(Global.Member(_, sig), _) if sig.isExtern =>
        sig.unmangled match {
          case Sig.Extern(name) =>
            RefCountOneAllocators.contains(name)
          case _ =>
            false
        }

      case _ =>
        false
    }

  // private def isManaged(ty: Type): Boolean =
  //   ty match {
  //     case _: Type.RefKind if ty != Type.Null && ty != Type.Unit => true
  //     case _                                                     => false
  //   }

  private def isManaged(value: Val): Boolean =
    isManaged(value.ty)

  private def localOf(value: Val): Set[Local] =
    value match {
      case Val.Local(id, _) => Set(id)
      case _                => Set.empty
    }

  private def localsOf(values: Iterable[Val]): Set[Local] =
    values.iterator.flatMap(localOf).toSet

  private def opUses(op: Op): Set[Local] = {
    val values: Seq[Val] = op match {
      case Op.Call(_, ptr, args) =>
        ptr +: args

      case Op.Load(_, ptr, _) =>
        Seq(ptr)

      case Op.Store(_, ptr, value, _) =>
        Seq(ptr, value)

      case Op.Elem(_, ptr, indexes) =>
        ptr +: indexes

      case Op.Extract(aggr, _) =>
        Seq(aggr)

      case Op.Insert(aggr, value, _) =>
        Seq(aggr, value)

      case Op.Stackalloc(_, n) =>
        Seq(n)

      case Op.Bin(_, _, l, r) =>
        Seq(l, r)

      case Op.Comp(_, _, l, r) =>
        Seq(l, r)

      case Op.Conv(_, _, value) =>
        Seq(value)

      case Op.Fence(_) =>
        Seq.empty

      case Op.Classalloc(_, zone) =>
        zone.toSeq

      case Op.Fieldload(_, obj, _) =>
        Seq(obj)

      case Op.Fieldstore(_, obj, _, value) =>
        Seq(obj, value)

      case Op.Field(obj, _) =>
        Seq(obj)

      case Op.Method(obj, _) =>
        Seq(obj)

      case Op.Dynmethod(obj, _) =>
        Seq(obj)

      case Op.Module(_) =>
        Seq.empty

      case Op.As(_, obj) =>
        Seq(obj)

      case Op.Is(_, obj) =>
        Seq(obj)

      case Op.Copy(value) =>
        Seq(value)

      case Op.SizeOf(_) | Op.AlignmentOf(_) =>
        Seq.empty

      case Op.Box(_, obj) =>
        Seq(obj)

      case Op.Unbox(_, obj) =>
        Seq(obj)

      case Op.Var(_) =>
        Seq.empty

      case Op.Varload(slot) =>
        Seq(slot)

      case Op.Varstore(slot, value) =>
        Seq(slot, value)

      case Op.Arrayalloc(_, init, zone) =>
        Seq(init) ++ zone.toSeq

      case Op.Arrayload(_, arr, idx) =>
        Seq(arr, idx)

      case Op.Arraystore(_, arr, idx, value) =>
        Seq(arr, idx, value)

      case Op.Arraylength(arr) =>
        Seq(arr)
    }

    localsOf(values)
  }

  private def nextArgs(next: Next): Seq[Val] =
    next match {
      case Next.Label(_, args) =>
        args

      case Next.Unwind(_, next) =>
        nextArgs(next)

      case Next.Case(_, next) =>
        nextArgs(next)

      case Next.None =>
        Seq.empty
    }

  private def unwindLocal(next: Next): Option[Val.Local] =
    next match {
      case Next.Unwind(exc, _) => Some(exc)
      case Next.Case(_, inner) => unwindLocal(inner)
      case _                   => None
    }

  private def isUnwind(next: Next): Boolean =
    unwindLocal(next).nonEmpty

  private def nextCaseUses(next: Next): Set[Local] =
    next match {
      case Next.Case(value, inner) =>
        localOf(value) ++ nextCaseUses(inner)

      case Next.Unwind(_, inner) =>
        nextCaseUses(inner)

      case _ =>
        Set.empty
    }

  private def instUses(inst: Inst): Set[Local] =
    inst match {
      case Inst.Label(_, _) =>
        Set.empty

      case Inst.Let(_, op, _) =>
        opUses(op)

      case Inst.Ret(value) =>
        localOf(value)

      case Inst.Jump(_) =>
        Set.empty

      case Inst.If(value, thenp, elsep) =>
        localOf(value) ++ nextCaseUses(thenp) ++ nextCaseUses(elsep)

      case Inst.Switch(value, default, cases) =>
        localOf(value) ++ nextCaseUses(default) ++
          cases.iterator.flatMap(nextCaseUses).toSet

      case Inst.Throw(value, _) =>
        localOf(value)

      case Inst.Unreachable(_) =>
        Set.empty

      case Inst.LinktimeIf(_, _, _) =>
        Set.empty
    }

  private def instDefs(inst: Inst): Set[Local] =
    inst match {
      case Inst.Let(id, _, _) => Set(id)
      case _                  => Set.empty
    }

  private def instUnwind(inst: Inst): Option[Next] =
    inst match {
      case Inst.Let(_, _, unwind) if unwind ne Next.None =>
        Some(unwind)

      case Inst.Throw(_, unwind) if unwind ne Next.None =>
        Some(unwind)

      case Inst.Unreachable(unwind) if unwind ne Next.None =>
        Some(unwind)

      case _ =>
        None
    }

  // private def classify(op: Op): DefinitionOwnership =
  //   if (!isManaged(op.resty)) {
  //     DefinitionOwnership.NotManaged
  //   } else {
  //     op match {
  //       // All Scala function calls return owned references.
  //       case _: Op.Call       => DefinitionOwnership.OwnedResult
  //       case _: Op.Classalloc => DefinitionOwnership.OwnedResult
  //       case _: Op.Arrayalloc => DefinitionOwnership.OwnedResult
  //       case _: Op.Box        => DefinitionOwnership.OwnedResult

  //       // Other reference-producing operations are borrowed.
  //       case _ => DefinitionOwnership.BorrowedResult
  //     }
  //   }

  private def classify(
      op: Op,
      refCountOnePointers: Set[Local]
  ): DefinitionOwnership =
    if (!isManaged(op.resty)) {
      DefinitionOwnership.NotManaged
    } else {
      op match {
        // A bitcast from a fresh allocation pointer adopts its initial
        // reference. It must not acquire another reference.
        case Op.Conv(Conv.Bitcast, _, Val.Local(source, Type.Ptr))
            if refCountOnePointers.contains(source) =>
          DefinitionOwnership.OwnedResult

        case _: Op.Call       => DefinitionOwnership.OwnedResult
        case _: Op.Classalloc => DefinitionOwnership.OwnedResult
        case _: Op.Arrayalloc => DefinitionOwnership.OwnedResult
        case _: Op.Box        => DefinitionOwnership.OwnedResult

        case _ => DefinitionOwnership.BorrowedResult
      }
    }

  private final case class Liveness(
      in: Map[Local, Set[Local]],
      before: Map[ProgramPoint, Set[Local]],
      after: Map[ProgramPoint, Set[Local]]
  )

  private def analyzeMethod(defn: Defn.Define): MethodPlan = {
    val graph = ControlFlow.Graph(defn.insts)

    val entry = graph.entry
    val parameters = entry.params.iterator.map(_.id).toSet

    val localTypes = mutable.Map.empty[Local, Type]

    graph.all.foreach { block =>
      block.params.foreach { param =>
        localTypes(param.id) = param.ty
      }

      block.insts.foreach {
        case Inst.Let(id, op, _) =>
          localTypes(id) = op.resty

        case _ =>
          ()
      }

      block.insts.foreach { inst =>
        instUnwind(inst).foreach { unwind =>
          unwindLocal(unwind).foreach { exc =>
            localTypes(exc.id) = exc.ty
          }
        }
      }
    }

    val refCountOnePointers: Set[Local] =
      graph.all.iterator
        .flatMap(_.insts.iterator)
        .collect {
          case Inst.Let(
                id,
                op @ Op.Call(_, callee, _),
                _
              )
              if op.resty == Type.Ptr &&
                isRefCountOneAllocator(callee) =>
            id
        }
        .toSet

    val definitions = mutable.Map.empty[Local, DefinitionOwnership]

    graph.all.foreach { block =>
      block.insts.foreach {
        case Inst.Let(id, op, _) =>
          definitions(id) = classify(op, refCountOnePointers)

        case _ =>
          ()
      }
    }

    val ownedLocals = mutable.Set.empty[Local]

    definitions.foreach {
      case (local, ownership) if ownership != DefinitionOwnership.NotManaged =>
        ownedLocals += local

      case _ =>
        ()
    }

    // Non-entry block parameters acquire their own reference on each
    // incoming edge. Method parameters remain borrowed.
    graph.all.foreach { block =>
      if (block.id != entry.id) {
        block.params.foreach { param =>
          if (isManaged(param.ty)) {
            ownedLocals += param.id
            definitions(param.id) = DefinitionOwnership.BorrowedResult
          }
        }
      }
    }

    // Exception values supplied by the unwinder are borrowed here.
    // They are not counted as ordinary owned local definitions.
    val exceptionLocals =
      graph.all.iterator
        .flatMap(_.insts.iterator)
        .flatMap(instUnwind)
        .flatMap(unwindLocal)
        .map(_.id)
        .toSet

    exceptionLocals.foreach(ownedLocals -= _)

    var nextTokenId = 0

    def freshToken(): Token = {
      val token = Token(nextTokenId)
      nextTokenId += 1
      token
    }

    val tokens =
      ownedLocals.iterator.map(local => local -> freshToken()).toMap

    val liveness = solveLiveness(graph)

    def edgeLive(
        target: ControlFlow.Block,
        next: Next,
        targetLiveIn: Map[Local, Set[Local]]
    ): Set[Local] = {
      val live = targetLiveIn.getOrElse(target.id, Set.empty)
      val paramIds = target.params.iterator.map(_.id).toSet
      // val liveParams = target.params.filter(param => live.contains(param.id))
      // val args = nextArgs(next)

      // val mappedArgs =
      //   liveParams
      //     .zip(args)
      //     .iterator
      //     .flatMap {
      //       case (_, arg) =>
      //         localOf(arg)
      //     }
      //     .toSet

      val args = nextArgs(next)

      require(
        target.params.length == args.length,
        s"Block argument mismatch for ${target.id}: " +
          s"${target.params.length} parameters, ${args.length} arguments"
      )

      val mappedArgs =
        target.params
          .zip(args)
          .iterator
          .collect {
            case (param, arg) if live.contains(param.id) =>
              localOf(arg)
          }
          .flatten
          .toSet

      val exceptionId = unwindLocal(next).map(_.id).toSet

      (live -- paramIds -- exceptionId) ++ mappedArgs
    }

    val beforeActions = mutable.Map.empty[ProgramPoint, Seq[Action]]
    val afterActions = mutable.Map.empty[ProgramPoint, Seq[Action]]
    val returnActions = mutable.Map.empty[ProgramPoint, Seq[Action]]
    val unwindActions = mutable.Map.empty[ProgramPoint, Seq[Action]]
    val edgeActions = mutable.Map.empty[EdgePoint, Seq[Action]]

    def decRefs(locals: Set[Local]): Seq[Action] =
      locals.iterator
        .filter(ownedLocals.contains)
        .toSeq
        .sortBy(_.id)
        .map { local =>
          Action.DecRef(
            Val.Local(local, localTypes(local)),
            tokens(local),
            "Decref set of locals"
          )
        }

    def transferReturn(
        point: ProgramPoint,
        value: Val
    ): Seq[Action] = {
      if (!isManaged(value)) {
        Seq.empty
      } else {
        value match {
          case Val.Local(local, _) if ownedLocals.contains(local) =>
            Seq(
              Action.Transfer(
                value,
                tokens(local),
                "transfer return (already owned)"
              )
            )

          case _ =>
            val token = freshToken()
            Seq(
              Action
                .IncRef(value, token, "incrementing before return (not owned)"),
              Action.Transfer(value, token, "transfer return")
            )
        }
      }
    }

    // Build edge-specific cleanup and block-parameter acquisitions.
    graph.all.foreach { block =>
      val terminatorIndex = block.insts.length - 1
      val terminator = block.insts(terminatorIndex)
      val point = ProgramPoint(block.id, terminatorIndex)

      terminator match {
        case _: Inst.Jump | _: Inst.If | _: Inst.Switch | _: Inst.LinktimeIf =>

          block.outEdges.filterNot(edge => isUnwind(edge.next)).foreach {
            edge =>
              val edgePoint =
                EdgePoint(point, edge.to.id, edge.next)

              val targetLive =
                edgeLive(edge.to, edge.next, liveness.in)

              val actions = mutable.ArrayBuffer.empty[Action]

              val liveInTarget =
                liveness.in.getOrElse(edge.to.id, Set.empty)

              val args = nextArgs(edge.next)

              edge.to.params.zip(args).foreach {
                case (param, arg) =>
                  if (liveInTarget.contains(param.id) &&
                      isManaged(param.ty) &&
                      isManaged(arg)) {
                    val token = tokens.getOrElse(
                      param.id,
                      throw new IllegalStateException(
                        s"Missing ownership token for block parameter ${param.id}"
                      )
                    )
                    actions += Action.IncRef(arg, token, "out edge incref")
                  }
              }

              val sourceLive =
                liveness.before.getOrElse(point, Set.empty)

              // Target block parameters receive their own references through the
              // INCREFs above. Do not count their incoming arguments as source locals
              // that remain live after the edge.
              val targetLiveAfterEdge =
                liveInTarget -- edge.to.params.iterator.map(_.id).toSet

              actions ++= decRefs(sourceLive -- targetLiveAfterEdge)

              if (actions.nonEmpty) {
                edgeActions(edgePoint) = actions.toSeq
              }
          }

        case Inst.Ret(value) =>
          val live = liveness.before.getOrElse(point, Set.empty)
          val returnedLocal = localOf(value)

          val actions = mutable.ArrayBuffer.empty[Action]
          actions ++= transferReturn(point, value)
          actions ++= decRefs(live -- returnedLocal)

          if (actions.nonEmpty) {
            returnActions(point) = actions.toSeq
          }

        case Inst.Throw(value, unwind) =>
          val live = liveness.before.getOrElse(point, Set.empty)
          val actions = mutable.ArrayBuffer.empty[Action]

          actions ++= transferReturn(point, value)

          if (unwind ne Next.None) {
            val target = graph.find(unwind.id)
            val handlerLive = edgeLive(target, unwind, liveness.in)
            actions ++= decRefs(live -- handlerLive -- localOf(value))
          } else {
            actions ++= decRefs(live -- localOf(value))
          }

          if (actions.nonEmpty) {
            unwindActions(point) = actions.toSeq
          }

        case Inst.Unreachable(unwind) =>
          val live = liveness.before.getOrElse(point, Set.empty)

          val keep =
            if (unwind ne Next.None) {
              edgeLive(graph.find(unwind.id), unwind, liveness.in)
            } else {
              Set.empty[Local]
            }

          val actions = decRefs(live -- keep)
          if (actions.nonEmpty) {
            unwindActions(point) = actions
          }

        case _ =>
          ()
      }
    }

    // Instruction-local acquisitions, call argument protections,
    // normal cleanup, and exceptional cleanup.
    graph.all.foreach { block =>
      block.insts.zipWithIndex.foreach {
        case (inst, index) =>
          val point = ProgramPoint(block.id, index)

          inst match {
            case Inst.Let(id, op, unwind) =>
              val before = mutable.ArrayBuffer.empty[Action]
              val after = mutable.ArrayBuffer.empty[Action]

              // Arguments are borrowed by the callee. Protect each managed
              // argument for the duration of the call.
              val callTokens =
                op match {
                  case Op.Call(_, m, args) =>
                    args.zipWithIndex.collect {
                      case (arg, argIndex) if isManaged(arg) =>
                        val token = freshToken()
                        before += Action.IncRef(
                          arg,
                          token,
                          s"Incrementing protected arg while calling ${m.show}"
                        )
                        (arg, token)
                    }

                  case _ =>
                    Seq.empty
                }

              // The result local acquires its own reference when the
              // operation returns a borrowed reference.
              definitions.get(id) match {
                case Some(DefinitionOwnership.BorrowedResult) =>
                  after += Action.IncRef(
                    Val.Local(id, op.resty),
                    tokens(id),
                    f"Incrementing borrowed result from operation ${op}"
                  )

                case _ =>
                  ()
              }

              // Normal return from a call releases its temporary argument refs.
              callTokens.foreach {
                case (arg, token) =>
                  after += Action.DecRef(
                    arg,
                    token,
                    "Decrementing releasing arg"
                  )
              }

              val liveBefore =
                liveness.before.getOrElse(point, Set.empty)

              val liveAfter =
                liveness.after.getOrElse(point, Set.empty)

              val candidates =
                liveBefore ++
                  (if (isManaged(op.resty)) Set(id) else Set.empty[Local])

              after ++= decRefs(candidates -- liveAfter)

              if (before.nonEmpty) {
                beforeActions(point) = before.toSeq
              }

              if (after.nonEmpty) {
                afterActions(point) = after.toSeq
              }

              // On unwind, the call result does not exist. Release temporary
              // argument protections and all owned locals not needed by handler.
              if (unwind ne Next.None) {
                val target = graph.find(unwind.id)
                val handlerLive = edgeLive(target, unwind, liveness.in)

                val exceptional = mutable.ArrayBuffer.empty[Action]

                callTokens.foreach {
                  case (arg, token) =>
                    exceptional += Action.DecRef(
                      arg,
                      token,
                      "Decrementing unwind release argument"
                    )
                }

                exceptional ++= decRefs(liveBefore -- handlerLive)

                if (exceptional.nonEmpty) {
                  unwindActions(point) = exceptional.toSeq
                }
              }

            case _ =>
              ()
          }
      }
    }

    MethodPlan(
      definitions = definitions.toMap,
      tokens = tokens,
      parameters = parameters,
      before = beforeActions.toMap,
      after = afterActions.toMap,
      onReturn = returnActions.toMap,
      onUnwind = unwindActions.toMap,
      onEdge = edgeActions.toMap
    )
  }

  private def solveLiveness(
      graph: ControlFlow.Graph
  ): Liveness = {

    val liveIn =
      mutable.Map.empty[Local, Set[Local]]

    graph.all.foreach { block =>
      liveIn(block.id) = Set.empty
    }

    def edgeLive(
        target: ControlFlow.Block,
        next: Next
    ): Set[Local] = {
      val targetLive = liveIn(target.id)
      val params = target.params
      val paramIds = params.iterator.map(_.id).toSet

      // val liveParams = params.filter(param => targetLive.contains(param.id))
      // val args = nextArgs(next)

      // val mappedArgs =
      //   liveParams
      //     .zip(args)
      //     .iterator
      //     .flatMap {
      //       case (_, arg) =>
      //         localOf(arg)
      //     }
      //     .toSet

      val args = nextArgs(next)

      require(
        target.params.length == args.length,
        s"Block argument mismatch for ${target.id}: " +
          s"${target.params.length} parameters, ${args.length} arguments"
      )

      val mappedArgs =
        target.params
          .zip(args)
          .iterator
          .collect {
            case (param, arg) if targetLive.contains(param.id) =>
              localOf(arg)
          }
          .flatten
          .toSet

      val exceptionId = unwindLocal(next).map(_.id).toSet

      (targetLive -- paramIds -- exceptionId) ++ mappedArgs
    }

    var changed = true

    while (changed) {
      changed = false

      graph.all.reverseIterator.foreach { block =>
        val normalOut =
          block.outEdges.iterator
            .filterNot(edge => isUnwind(edge.next))
            .flatMap(edge => edgeLive(edge.to, edge.next))
            .toSet

        var live = normalOut

        block.insts.reverseIterator.foreach { inst =>
          val exceptionalLive =
            instUnwind(inst).iterator.flatMap { unwind =>
              val target = graph.find(unwind.id)
              edgeLive(target, unwind)
            }.toSet

          live = instUses(inst) ++
            ((live ++ exceptionalLive) -- instDefs(inst))
        }

        if (live != liveIn(block.id)) {
          liveIn(block.id) = live
          changed = true
        }
      }
    }

    val before =
      mutable.Map.empty[ProgramPoint, Set[Local]]

    val after =
      mutable.Map.empty[ProgramPoint, Set[Local]]

    graph.all.foreach { block =>
      val normalOut =
        block.outEdges.iterator
          .filterNot(edge => isUnwind(edge.next))
          .flatMap(edge => edgeLive(edge.to, edge.next))
          .toSet

      var live = normalOut

      block.insts.indices.reverseIterator.foreach { index =>
        val inst = block.insts(index)
        val point = ProgramPoint(block.id, index)

        // This is the state on the normal continuation.
        after(point) = live

        val exceptionalLive =
          instUnwind(inst).iterator.flatMap { unwind =>
            val target = graph.find(unwind.id)
            edgeLive(target, unwind)
          }.toSet

        live = instUses(inst) ++
          ((live ++ exceptionalLive) -- instDefs(inst))

        before(point) = live
      }
    }

    Liveness(
      in = liveIn.toMap,
      before = before.toMap,
      after = after.toMap
    )
  }
}

// package scala.scalanative.codegen

// import scala.collection.mutable

// import scalanative.nir.*

// /** Ownership analysis performed before Lower.
//  *
//  * Each managed local definition owns one independent Python reference.
//  * There is no alias tracking: copying a managed reference creates a new
//  * ownership token.
//  *
//  * Function parameters are borrowed.
//  * Function return values are owned.
//  */
// private[codegen] object PyRefCounting {

//   final case class Token(id: Int)

//   sealed trait DefinitionOwnership

//   object DefinitionOwnership {
//     /** The operation already produced an owned reference. */
//     case object OwnedResult extends DefinitionOwnership

//     /** The operation produced a borrowed reference; acquire ownership. */
//     case object BorrowedResult extends DefinitionOwnership

//     /** The result is not a Python-managed reference. */
//     case object NotManaged extends DefinitionOwnership
//   }

//   sealed trait Action

//   object Action {
//     final case class IncRef(value: Val, token: Token) extends Action
//     final case class DecRef(value: Val, token: Token) extends Action
//     final case class Transfer(value: Val, token: Token) extends Action
//   }

//   final case class Definition(
//       local: Val.Local,
//       ownership: DefinitionOwnership,
//       token: Option[Token]
//   )

//   final case class InstructionPlan(
//       definitions: Seq[Definition],
//       before: Seq[Action],
//       after: Seq[Action]
//   )

//   final case class MethodPlan(
//       name: Global,
//       parameters: Set[Val.Local],
//       instructions: Map[Int, InstructionPlan],
//       returnActions: Map[Int, Seq[Action]]
//   )

//   final case class Plans(
//       methods: Map[Global.Member, MethodPlan]
//   )

//   def analyze(defns: Seq[Defn]): Plans = {
//     val methods = defns.collect {
//       case defn: Defn.Define =>
//         defn.name -> analyzeMethod(defn)
//     }.toMap

//     Plans(methods)
//   }

//   private val PtrClass = Global.Top("scala.scalanative.unsafe.Ptr")

//   private def isManagedRef(ty: Type): Boolean = {
//     if (ty == Type.Unit || ty == Type.Ptr) {
//         return false
//     }

//     ty match {
//       case t: Type.RefKind => {
//         if(t.className == PtrClass) {
//           return false
//         }
//         true
//       }
//       case _               => false
//     }
//   }

//   private def analyzeMethod(defn: Defn.Define): MethodPlan = {
//     val instructions = defn.insts

//     val entryParams = instructions.head match {
//       case Inst.Label(_, params) =>
//         // params.iterator.map(_.id).toSet
//         params.iterator.toSet
//       case other =>
//         throw new IllegalArgumentException(
//           s"Expected entry label in ${defn.name}, found $other"
//         )
//     }

//     var nextToken = 0

//     def freshToken(): Token = {
//       val token = Token(nextToken)
//       nextToken += 1
//       token
//     }

//     val instructionPlans =
//       mutable.Map.empty[Int, InstructionPlan]

//     val returnActions =
//       mutable.Map.empty[Int, Seq[Action]]

//     instructions.zipWithIndex.foreach {
//       case (Inst.Let(local, op, _), index) =>
//         val ownership =
//           classifyDefinition(op)

//         val token =
//           ownership match {
//             case DefinitionOwnership.NotManaged =>
//               None
//             case _ =>
//               Some(freshToken())
//           }

//         val before =
//           ownership match {
//             case DefinitionOwnership.BorrowedResult =>
//               Seq(Action.IncRef(Val.Local(local, op.resty), token.get))
//             case _ =>
//               Seq.empty
//           }

//         instructionPlans(index) =
//           InstructionPlan(
//             definitions = Seq(
//               Definition(Val.Local(local, op.resty), ownership, token)
//             ),
//             before = before,
//             after = Seq.empty
//           )

//       case (Inst.Ret(value), index) =>
//         val actions =
//           value match {
//             case Val.Local(local, ty) if isManagedRef(ty) =>
//               Seq(Action.Transfer(value, freshToken()))
//             case _ =>
//               Seq.empty
//           }

//         returnActions(index) = actions

//       case _ =>
//         ()
//     }

//     MethodPlan(
//       name = defn.name,
//       parameters = entryParams,
//       instructions = instructionPlans.toMap,
//       returnActions = returnActions.toMap
//     )
//   }

//   private def classifyDefinition(op: Op): DefinitionOwnership = {
//     if (!isManagedRef(op.resty)) {
//       DefinitionOwnership.NotManaged
//     } else {
//       op match {
//         // These operations create a new object and return an owned ref.
//         case _: Op.Classalloc =>
//           DefinitionOwnership.OwnedResult

//         case _: Op.Arrayalloc =>
//           DefinitionOwnership.OwnedResult

//         // Scala methods follow the owned-return convention.
//         case _: Op.Call =>
//           DefinitionOwnership.OwnedResult

//         // These operations produce references borrowed from existing
//         // objects or storage.
//         case _: Op.Fieldload =>
//           DefinitionOwnership.BorrowedResult

//         case _: Op.Arrayload =>
//           DefinitionOwnership.BorrowedResult

//         // Copying a reference into another NIR local creates an
//         // independent ownership token in this simple model.
//         case _: Op.Copy =>
//           DefinitionOwnership.BorrowedResult

//         case _: Op.As =>
//           DefinitionOwnership.BorrowedResult

//         // Modules have static lifetime.
//         case _: Op.Module =>
//           DefinitionOwnership.NotManaged

//         // Do not silently guess for an unclassified reference operation.
//         case other =>
//           throw new UnsupportedOperationException(
//             s"Unclassified managed-reference operation: $other"
//           )
//       }
//     }
//   }
// }
