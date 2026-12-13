package scala.scalanative
package codegen

import scala.collection.mutable

import scala.scalanative.build.Logger
import scala.scalanative.linker.{
  Class, Field, ReachabilityAnalysis, ScopeInfo, Unavailable
}
import scala.scalanative.nir.Type
import scala.scalanative.nir.Type.{
  ArrayValue, Bool, Int128, Ptr, Ref, Size, StructValue, Var, Vararg, Virtual
}
import scala.scalanative.util.unreachable

// scalafmt: { maxColumn = 120}
private[codegen] object Generate {
  private implicit val pos: nir.SourcePosition = nir.SourcePosition.NoPosition
  private implicit val scopeId: nir.ScopeId = nir.ScopeId.TopLevel

  val pyGeneratedFunctions = mutable.ArrayBuffer[nir.Defn.Define]()

  import Impl._
  import PythonHelper._

  def apply(entry: Option[nir.Global.Top], defns: Seq[nir.Defn])(implicit
      meta: Metadata
  ): Seq[nir.Defn] =
    (new Impl(entry, defns)).generate()

  implicit def reachabilityAnalysis(implicit meta: Metadata): ReachabilityAnalysis.Result = meta.analysis

  private val FIELD_TY_BOOL = 1
  private val FIELD_TY_BYTE = 2
  private val FIELD_TY_CHAR = 3
  private val FIELD_TY_SHORT = 4
  private val FIELD_TY_INT = 5
  private val FIELD_TY_LONG = 6
  private val FIELD_TY_FLOAT = 7
  private val FIELD_TY_DOUBLE = 8
  private val FIELD_TY_STRING = 9
  private val FIELD_TY_REF = 10

  private val FIELD_FLAG_CONST = 1;

  private val RTTI_FLAG_CONST = 1;

  // as defined in https://docs.python.org/3/c-api/structures.html#c.PyMethodDef
  private val PyMethodDefTy =
    nir.Type.StructValue(
      Seq(
        nir.Type.Ptr, // ml_name
        nir.Type.Ptr, // ml_meth
        nir.Type.Int, // ml_flags
        nir.Type.Ptr // ml_doc
      )
    )

  private val PyFieldTy =
    nir.Type.StructValue(
      Seq(
        nir.Type.Ptr, // name
        nir.Type.Int, // offset
        nir.Type.Int, // type
        nir.Type.Int // flags
      )
    )

  private val PySlotsTy =
    nir.Type.StructValue(Seq(nir.Type.Ptr, nir.Type.Ptr, nir.Type.Ptr, nir.Type.Ptr, nir.Type.Int))

  private def pyMethodDefsName(cls: linker.Class): nir.Global.Member =
    cls.name.member(nir.Sig.Generated("pyMethodDefs"))

  private def pyFieldsName(cls: linker.Class): nir.Global.Member =
    cls.name.member(nir.Sig.Generated("pyFields"))

  private def pySlotsName(cls: linker.Class): nir.Global.Member =
    cls.name.member(nir.Sig.Generated("pySlots"))

  private def cString(value: String): nir.Val =
    nir.Val.Const(
      nir.Val.ByteString(
        value.getBytes(java.nio.charset.StandardCharsets.UTF_8)
      )
    )

  private def methodDefValue(
      name: String,
      callback: nir.Global.Member,
      flags: Int
  ): nir.Val =
    nir.Val.StructValue(
      Seq(
        cString(name),
        nir.Val.Global(callback, nir.Type.Ptr),
        nir.Val.Int(flags),
        nir.Val.Null
      )
    )

  private def pythonFieldValue(
      name: String,
      offset: Int,
      ty: Int,
      flags: Int
  ): nir.Val =
    nir.Val.StructValue(
      Seq(
        cString(name),
        nir.Val.Int(offset),
        nir.Val.Int(ty),
        nir.Val.Int(flags)
      )
    )

  private val PyMethodDefTerminator: nir.Val =
    nir.Val.StructValue(
      Seq(
        nir.Val.Null,
        nir.Val.Null,
        nir.Val.Int(0),
        nir.Val.Null
      )
    )

  private val PyFieldTerminator: nir.Val =
    nir.Val.StructValue(
      Seq(
        nir.Val.Null,
        nir.Val.Int(0),
        nir.Val.Int(0),
        nir.Val.Int(0)
      )
    )

  private class Impl(entry: Option[nir.Global.Top], defns: Seq[nir.Defn])(implicit
      meta: Metadata
  ) {
    val buf = mutable.UnrolledBuffer.empty[nir.Defn]

    def generate(): Seq[nir.Defn] = {
      genDefnsExcludingGenerated()
      genInjects()
      if (meta.usesPythonAbi) {
        genPythonDecl()
      }

      entry.fold(genLibraryInit())(genMain(_))
      genClassMetadata()
      genTraitMetadata()
      genModuleAccessors()
      genModuleArray()
      genModuleArraySize()
      genScanableTypesIds()
      genWeakRefUtils()
      genArrayIds()

      buf.toSeq
    }

    private def declareCFunction(name: String, sig: nir.Type.Function): nir.Val.Global = {
      val global = extern(name)

      buf.find(_.name == global) match {
        case Some(decl: nir.Defn.Declare) =>
          require(decl.ty == sig, s"Conflicting declaration for $name: ${decl.ty} != $sig")

        case Some(defn: nir.Defn.Define) =>
          require(defn.ty == sig, s"Conflicting definition for $name: ${defn.ty} != $sig")

        case Some(other) =>
          throw new IllegalStateException(
            s"$name already exists as an incompatible NIR definition: $other"
          )

        case None =>
          buf += nir.Defn.Declare(
            nir.Attrs.None,
            global,
            sig
          )
      }

      nir.Val.Global(global, nir.Type.Ptr)
    }

    private def genPythonDecl(): Unit =
      buf += nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), PySetTypeName, PySetTypeSig)
    buf += nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), PyCheckArgCountDecl.name, PyCheckArgCountSig)
    buf += nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), UnboxToPythonDecl.name, UnboxToPythonSig)
    buf += nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), CheckObjectTypeDecl.name, CheckObjectTypeSig)

    declareCFunction("PyTuple_GetItem", PyTupleGetItemSig)
    declareCFunction("PyErr_Occurred", PyErrOccurredSig)
    declareCFunction("PyLong_AsLongLong", PyLongAsLongLongSig)
    declareCFunction("PyFloat_AsDouble", PyFloatAsDoubleSig)
    declareCFunction("PyObject_IsTrue", PyObjectIsTrueSig)
    declareCFunction("PyLong_FromLongLong", PyLongFromLongLongSig)
    declareCFunction("PyLong_FromSsize_t", PyLongFromSsizeSig)
    declareCFunction("PyLong_FromVoidPtr", PyLongFromVoidPtrSig)
    declareCFunction("PyFloat_FromDouble", PyFloatFromDoubleSig)

    declareCFunction("PyBool_Check_fn", PyBoolCheckSig)
    declareCFunction("PyLong_Check_fn", PyLongCheckSig)
    declareCFunction("PyFloat_Check_fn", PyFloatCheckSig)
    declareCFunction("PyUnicode_Check_fn", PyUnicodeCheckSig)

    declareCFunction("scalanative_python_bool", PyBoolFromIntSig)
    declareCFunction("scalanative_python_none", PyNoneSig)

    declareCFunction("PyLong_AsSsize_t", PyLongAsSsizeSig)
    declareCFunction("PyLong_AsVoidPtr", PyLongAsVoidPtrSig)
    declareCFunction("PyTuple_Size", PyTupleSizeSig)
    declareCFunction("Py_IncRef", PyIncRefSig)

    declareCFunction("scalanative_Py_XIncRef", PyXIncRefSig)
    declareCFunction("scalanative_Py_XDecRef", PyXDecRefSig)

    declareCFunction("scalanative_python_no_matching_overload", PythonNoMatchingOverloadSig)

    private def collectStringLiterals(): Seq[nir.Val.String] = {
      val strings = mutable.LinkedHashSet.empty[String]

      val traverse = new nir.Traverse {
        override def onVal(value: nir.Val): Unit =
          value match {
            case s: nir.Val.String =>
              strings += s.value
            case _ =>
          }
      }

      // All strings already present in the reachable input NIR.
      traverse.onDefns(defns)

      // Strings synthesized while generating Scala RTTI.
      meta.classes.foreach { cls =>
        traverse.onVal(meta.rtti(cls).value)
      }

      meta.traits.foreach { trt =>
        traverse.onVal(meta.rtti(trt).value)
      }

      strings.toSeq.map(nir.Val.String.apply)
    }

    def genDefnsExcludingGenerated(): Unit = {
      buf ++= defns
    }

    def genInjects(): Unit = {
      buf += InitDecl
      buf ++= Lower.injects
    }

    private def pythonMethodsFor(cls: linker.Class): Seq[(String, Seq[linker.Method])] = {
      val bySignature = mutable.LinkedHashMap.empty[nir.Sig, linker.Method]

      def addDeclaredMethods(scope: linker.ScopeInfo): Unit = {
        scope.members.foreach {
          case method: linker.Method if method.name.sig.isMethod && method.ty.args.length > 0 =>
            // Class declarations are visited first, so they take precedence
            // over the same signature declared by a trait.
            // println(s"  ${method.name.sig.unmangled.show} | ${method.name.show}")
            // println(s"  ${method.name.sig.unmangled.show}\t(${scope.name.id}, ${scope.name.show})")
            bySignature.getOrElseUpdate(method.name.sig, method)

          case _ => ()
        }
      }

      // Only declarations owned by this class.
      addDeclaredMethods(cls)

      // Include interface/trait declarations, including inherited supertraits,
      // but never traverse the class's parent class.
      val visitedTraits = mutable.LinkedHashSet.empty[linker.Trait]

      def visitTrait(traitInfo: linker.Trait): Unit = {
        if (visitedTraits.add(traitInfo)) {
          addDeclaredMethods(traitInfo)
          traitInfo.traits.foreach(visitTrait)
        }
      }

      cls.traits.foreach(visitTrait)

      // PyMethodDef uses a name, not a Scala signature. Group overloads by
      // source-level method name so they can share one Python dispatcher.
      val byPythonName = mutable.LinkedHashMap.empty[String, mutable.ArrayBuffer[linker.Method]]

      bySignature.values.foreach { method =>
        method.name.sig.unmangled match {
          case nir.Sig.Method(id, _, _) =>
            byPythonName
              .getOrElseUpdate(id, mutable.ArrayBuffer.empty[linker.Method])
              .append(method)

          case _ =>
            ()
        }
      }

      byPythonName.iterator.map {
        case (name, methods) => name -> methods.toSeq
      }.toSeq
    }

    private def pythonFieldsFor(cls: linker.Class): Seq[(String, Seq[linker.Field])] = {
      val bySignature = mutable.LinkedHashMap.empty[nir.Sig, linker.Field]

      def addDeclaredMethods(scope: linker.ScopeInfo): Unit = {
        scope.members.foreach {
          case field: linker.Field if field.name.sig.isField =>
            // Class declarations are visited first, so they take precedence
            // over the same signature declared by a trait.
            // println(s"  ${method.name.sig.unmangled.show} | ${method.name.show}")
            // println(s"  ${method.name.sig.unmangled.show}\t(${scope.name.id}, ${scope.name.show})")
            bySignature.getOrElseUpdate(field.name.sig, field)

          case _ => ()
        }
      }

      // Only declarations owned by this class.
      addDeclaredMethods(cls)

      // Include interface/trait declarations, including inherited supertraits,
      // but never traverse the class's parent class.
//       val visitedTraits = mutable.LinkedHashSet.empty[linker.Trait]
//
//       def visitTrait(traitInfo: linker.Trait): Unit = {
//         if (visitedTraits.add(traitInfo)) {
//           addDeclaredMethods(traitInfo)
//           traitInfo.traits.foreach(visitTrait)
//         }
//       }
//
//       cls.traits.foreach(visitTrait)

      // PyMethodDef uses a name, not a Scala signature. Group overloads by
      // source-level method name so they can share one Python dispatcher.
      val byPythonName = mutable.LinkedHashMap.empty[String, mutable.ArrayBuffer[linker.Field]]

      bySignature.values.foreach { method =>
        method.name.sig.unmangled match {
          case nir.Sig.Field(id, _) =>
            byPythonName
              .getOrElseUpdate(id, mutable.ArrayBuffer.empty[linker.Field])
              .append(method)

          case _ =>
            ()
        }
      }

      byPythonName.iterator.map {
        case (name, fields) => name -> fields.toSeq
      }.toSeq
    }

    private def pythonCallbackName(cls: linker.Class, pythonName: String): nir.Global.Member =
      cls.name.member(nir.Sig.Generated(s"python_${pythonName}_dispatch"))

    private def pythonOverloadCallbackName(
        cls: linker.Class,
        pythonName: String,
        method: linker.Method
    ): nir.Global.Member =
      cls.name.member(nir.Sig.Generated(s"python_${pythonName}_overload_${method.name.sig.mangle}"))

    private def pythonCallbackForTarget(
        safeTarget: nir.Defn.Define,
        callbackName: nir.Global.Member
    )(implicit meta: Metadata): nir.Defn.Define = {
      import nir._

      implicit val pos: nir.SourcePosition = safeTarget.pos
      implicit val scopeId: nir.ScopeId = nir.ScopeId.TopLevel

      implicit val fresh: nir.Fresh = nir.Fresh()

      val methodTy = safeTarget.ty
      val methodArgTypes = methodTy.args

      require(methodArgTypes.nonEmpty, s"Expected an instance method with a receiver: ${safeTarget.name}")

      val receiverTy = methodArgTypes.head
      val paramTypes = methodArgTypes.tail
      val resultTy = methodTy.ret

      /*
       * CPython PyCFunction / METH_VARARGS:
       * PyObject *callback(PyObject *self, PyObject *args)
       */
      val callbackTy = Type.Function(Seq(Type.Ptr, Type.Ptr), Type.Ptr)

      val entryLabel = fresh()
      val failureLabel = fresh()

      // Each argument gets a block; the last block invokes the Scala method.
      val argLabels = (0 to paramTypes.length).map(_ => fresh())
      val resultLabel = fresh()

      val self = Val.Local(fresh(), Type.Ptr)
      val pyArgs = Val.Local(fresh(), Type.Ptr)

      val insts = mutable.ArrayBuffer.empty[Inst]

      def emit(op: Op): Val.Local = {
        val id = fresh()
        insts += Inst.Let(id, op, Next.None)
        Val.Local(id, op.resty)
      }

      def cCall(decl: Defn.Declare, args: Seq[Val]): Val.Local =
        emit(Op.Call(decl.ty, Val.Global(decl.name, Type.Ptr), args))

      def branchToFailureIfPythonError(nextLabel: Local): Unit = {
        val error = cCall(PyErrOccurredDecl, Seq.empty)
        val noError = emit(Op.Comp(Comp.Ieq, Type.Ptr, error, Val.Null))

        insts += Inst.If(noError, Next.Label(nextLabel, Nil), Next.Label(failureLabel, Nil))
      }

      /*
       * Python object -> NIR parameter.
       *
       * This deliberately supports scalar types first.
       */
      def pythonArgument(item: Val, expected: Type): Val = expected match {
        case Type.Bool =>
          val truth = cCall(PyObjectIsTrueDecl, Seq(item))
          emit(Op.Comp(Comp.Ine, Type.Int, truth, Val.Int(0)))

        case Type.Byte | Type.Short | Type.Char | Type.Int =>
          val wide = cCall(PyLongAsLongLongDecl, Seq(item))
          emit(Op.Conv(Conv.Trunc, expected, wide))

        case Type.Long =>
          cCall(PyLongAsLongLongDecl, Seq(item))

        case Type.Float =>
          val doubleValue = cCall(PyFloatAsDoubleDecl, Seq(item))
          emit(Op.Conv(Conv.Fptrunc, Type.Float, doubleValue))

        case Type.Double =>
          cCall(PyFloatAsDoubleDecl, Seq(item))

        case Type.Size =>
          cCall(PyLongAsSsizeDecl, Seq(item))

        case Type.Ptr =>
          cCall(PyLongAsVoidPtrDecl, Seq(item))

        case knownSizeThing: Type if knownSizeThing.hasKnownSize => item

        case ref: Type.RefKind =>
          /*
           * Only safe when `item` is already an instance of the
           * corresponding Scala Native class/type.
           *
           * Do not use this cast for ordinary Python built-ins such
           * as Python int or str.
           */
          val ret = emit(Op.Conv(Conv.Bitcast, ref, item))
          cCall(PyIncRefDecl, Seq(ret))
          ret

        case nothing if Type.isNothing(nothing) =>
          item

        case other =>
          throw new UnsupportedOperationException(s"Unsupported Python callback parameter type: $other")
      }

      /*
       * Scala result -> a new Python reference.
       */
      def pythonReturnValue(result: Val): Val = resultTy match {
        case Type.Unit =>
          cCall(PyNoneDecl, Seq.empty)

        case Type.Bool =>
          val asInt = emit(Op.Conv(Conv.Zext, Type.Int, result))
          cCall(PyBoolFromIntDecl, Seq(asInt))

        case Type.Byte | Type.Short | Type.Int =>
          val asLongLong = emit(Op.Conv(Conv.Sext, Type.Long, result))
          cCall(PyLongFromLongLongDecl, Seq(asLongLong))

        case Type.Char =>
          val asLongLong = emit(Op.Conv(Conv.Zext, Type.Long, result))
          cCall(PyLongFromLongLongDecl, Seq(asLongLong))

        case Type.Long =>
          cCall(PyLongFromLongLongDecl, Seq(result))

        case Type.Float =>
          val asDouble = emit(Op.Conv(Conv.Fpext, Type.Double, result))
          cCall(PyFloatFromDoubleDecl, Seq(asDouble))

        case Type.Double =>
          cCall(PyFloatFromDoubleDecl, Seq(result))

        case Type.Size =>
          cCall(PyLongFromSsizeDecl, Seq(result))

        case Type.Ptr =>
          cCall(PyLongFromVoidPtrDecl, Seq(result))

        case ref: Type.RefKind =>
          val ptr =
            if (result.ty == Type.Ptr) result
            else emit(Op.Conv(Conv.Bitcast, Type.Ptr, result))

          // cCall(PyXIncRefDecl, Seq(ptr))
          cCall(UnboxToPythonDecl, Seq(ptr))

        case nothing if Type.isNothing(nothing) =>
          val ptr = emit(Op.Conv(Conv.Bitcast, Type.Ptr, result))
          cCall(UnboxToPythonDecl, Seq(ptr))

        case other =>
          throw new UnsupportedOperationException(s"Unsupported Python callback return type: $other")
      }

      insts += Inst.Label(entryLabel, Seq(self, pyArgs))

      /*
       * Validate exact arity before indexing the tuple.
       *
       * Failure means the C helper has already set Python's
       * error indicator.
       */
      val arityStatus = cCall(PyCheckArgCountDecl, Seq(pyArgs, Val.Size(paramTypes.length.toLong)))
      val arityOK = emit(Op.Comp(Comp.Ieq, Type.Int, arityStatus, Val.Int(0)))

      insts += Inst.If(arityOK, Next.Label(argLabels.head, Nil), Next.Label(failureLabel, Nil))

      val convertedArgs = mutable.ArrayBuffer.empty[Val]

      /*
       * Convert each argument separately. If a conversion sets
       * the Python error indicator, jump directly to failure.
       */
      for (i <- paramTypes.indices) {
        insts += Inst.Label(argLabels(i), Nil)

        val item = cCall(PyTupleGetItemDecl, Seq(pyArgs, Val.Size(i.toLong)))
        val converted = pythonArgument(item, paramTypes(i))

        convertedArgs += converted

        branchToFailureIfPythonError(argLabels(i + 1))
      }

      /*
       * The last argument block flows here.
       * `self` is the receiver; the method signature includes it
       * as its first NIR argument.
       */
      insts += Inst.Label(argLabels(paramTypes.length), Nil)

      // val receiver =
      //   if (receiverTy == Type.Ptr) self
      //   else emit(Op.Conv(Conv.Bitcast, receiverTy, self))

      val receiver = self

      val callArgs = receiver +: convertedArgs.toSeq

      val result = emit(Op.Call(safeTarget.ty, Val.Global(safeTarget.name, Type.Ptr), callArgs))

      /*
       * The safe sibling catches Scala Throwables and sets Python's
       * error indicator. Do not attempt to convert its failure
       * sentinel into a normal Python result.
       */
      branchToFailureIfPythonError(resultLabel)
      insts += Inst.Label(resultLabel, Nil)

      val pyResult = pythonReturnValue(result)
      insts += Inst.Ret(pyResult)

      /*
       * All paths reaching this label must already have a Python
       * exception set: wrong arity, bad conversion, or a Scala error
       * translated by the exception-safe sibling.
       */
      insts += Inst.Label(failureLabel, Nil)
      insts += Inst.Ret(Val.Null)

      val definition = Defn.Define(Attrs.None, callbackName, callbackTy, insts.toSeq)

      pyGeneratedFunctions += definition

      definition
    }

    private def pythonArity(method: linker.Method): Int = {
      def arityOf(sig: nir.Sig): Int =
        sig.unmangled match {
          case nir.Sig.Method(_, types, _) =>
            require(types.nonEmpty, s"Missing return type in signature: ${sig.show}")
            types.length - 1

          case nir.Sig.Proxy(_, types) =>
            require(types.nonEmpty, s"Missing return type in signature: ${sig.show}")
            types.length - 1

          case nir.Sig.Duplicate(original, _) =>
            arityOf(original)

          case other =>
            throw new IllegalArgumentException(s"Unsupported Python overload signature: $other")
        }

      arityOf(method.name.sig)
    }

    private lazy val definesByName: Map[nir.Global.Member, nir.Defn.Define] =
      defns.collect {
        case d: nir.Defn.Define => d.name -> d
      }.toMap

    private def genPythonSlots(cls: linker.Class): Unit = {
      // println(s"Searching methods for ${cls.name.id}")
      val methods = pythonMethodsFor(cls)

      val entries: Seq[nir.Val] =
        methods.flatMap {
          case (pythonName, overloads) =>
            val concrete = overloads.filter(_.isConcrete)

            if (concrete.isEmpty) {
              Seq.empty
            } else {
              buf ++= pythonOverloadDispatcherFor(cls, pythonName, concrete)

              Seq(methodDefValue(pythonName, pythonCallbackName(cls, pythonName), 1 /* METH_VARARGS */ ))
            }
        } :+ PyMethodDefTerminator

      val fields = pythonFieldsFor(cls)

      val layout = meta.layout(cls)

      val fieldEntries: Seq[nir.Val] =
        fields.flatMap {
          case (pythonName, fields) =>
            fields.map(field => {
              val fieldIndex = layout.entries.indexOf(field)

              // Absolute offset from object start (including header)
              // val absOffset: Long = layout.layout.tys(fieldIndex).offset

              // Offset of the first non-header field (equals the header size + alignment padding)
              // val headerBytes: Long = layout.layout.fieldOffsets(meta)(fieldIndex)
              // Or if you only have the header types: MemoryLayout(ObjectHeader.layout).size

              pythonFieldValue(
                pythonName,
                layout.layout.fieldOffsets(meta)(fieldIndex).toInt,
                // layout.layout.tys(layout.entries.indexOf(field)).offset.toInt,
                field.ty match {
                  case Bool                      => FIELD_TY_BOOL
                  case Type.Char                 => FIELD_TY_CHAR
                  case Type.Byte                 => FIELD_TY_BYTE
                  case Type.Short                => FIELD_TY_SHORT
                  case Type.Int                  => FIELD_TY_INT
                  case Size | Type.Long | Int128 => FIELD_TY_LONG
                  case Type.Float                => FIELD_TY_FLOAT
                  case Type.Double               => FIELD_TY_DOUBLE

                  // case Size | Type.Char | Type.Byte | Type.Short | Type.Int | Type.Long | Int128 => FIELD_TY_LONG
                  // case Type.Float | Type.Double => FIELD_TY_FLOAT
                  case _ => FIELD_TY_REF
                },
                if (field.attrs.isFinal || field.isConst) { FIELD_FLAG_CONST }
                else { 0 }
              )
            })
        } :+ PyFieldTerminator

      if (!buf.exists(_.name == PyTupleSizeDecl.name))
        buf += PyTupleSizeDecl

      if (!buf.exists(_.name == PythonNoMatchingOverloadDecl.name))
        buf += PythonNoMatchingOverloadDecl

      val methodArrayName = pyMethodDefsName(cls)
      val methodArrayTy = nir.Type.ArrayValue(PyMethodDefTy, entries.length)

      val fieldsName = pyFieldsName(cls)
      val fieldsTy = nir.Type.ArrayValue(PyFieldTy, fieldEntries.length)

      buf += nir.Defn.Const(
        nir.Attrs.None,
        methodArrayName,
        methodArrayTy,
        nir.Val.ArrayValue(PyMethodDefTy, entries)
      )(cls.position)

      buf += nir.Defn.Const(
        nir.Attrs.None,
        fieldsName,
        fieldsTy,
        nir.Val.ArrayValue(PyFieldTy, fieldEntries)
      )(cls.position)

      val constantModule = cls.isConstantModule || cls.name.id.endsWith("$")

      val slotsValue = nir.Val.StructValue(
        Seq(
          nir.Val.Global(methodArrayName, nir.Type.Ptr),
          nir.Val.Null,
          nir.Val.Null,
          nir.Val.Global(fieldsName, nir.Type.Ptr),
          nir.Val.Int(if (constantModule) RTTI_FLAG_CONST else 0)
        )
      )
      buf += nir.Defn.Var(nir.Attrs.None, pySlotsName(cls), PySlotsTy, slotsValue)(cls.position)
    }

    def computeSpecificity(method: linker.Method): Int = {
      method.ty.args
        .map(_ match {
          case Bool        => 100
          case Type.Char   => 99
          case Type.Byte   => 98
          case Type.Short  => 97
          case Type.Int    => 96
          case Type.Long   => 95
          case Ptr         => 94
          case Size        => 93
          case Int128      => 92
          case Type.Float  => 91
          case Type.Double => 90
          // case Type.Ref(r, e, n) if r.id => 0
          case nir.Type.Ref(name, _, _) if name.id == "java.lang.Object" => 0
          case other                                                     => 1
        })
        .sum
    }

    sealed trait RuntimeTypeCheck
    case class PyTypeCheck(decl: nir.Defn.Declare) extends RuntimeTypeCheck
    case class LongRange(min: Long, max: Long) extends RuntimeTypeCheck
    case class RttiCheck(rtti: nir.Val.Global) extends RuntimeTypeCheck

    private def pythonPredicateFor(tpe: nir.Type): Option[Seq[RuntimeTypeCheck]] = tpe match {
      case nir.Type.Bool =>
        Some(Seq(PyTypeCheck(PyBoolCheckDecl)))

      case nir.Type.Byte | nir.Type.Short | nir.Type.Int | nir.Type.Long | nir.Type.Size =>
        Some(
          Seq(
            PyTypeCheck(PyLongCheckDecl),
            tpe match {
              case Type.Byte  => LongRange(Byte.MinValue, Byte.MaxValue)
              case Type.Short => LongRange(Short.MinValue, Short.MaxValue)
              case Type.Int   => LongRange(Int.MinValue, Int.MaxValue)
              case Type.Long  => LongRange(Long.MinValue, Long.MaxValue)
              case Type.Size  => LongRange(Long.MinValue, Long.MaxValue)
              case _          => unreachable
            }
          )
        )

      case nir.Type.Float | nir.Type.Double =>
        Some(Seq(PyTypeCheck(PyFloatCheckDecl)))

      case nir.Type.Char =>
        Some(Seq(PyTypeCheck(PyLongCheckDecl))) // Assumes Char is passed as an integer code unit.

      case nir.Type.Ref(name, _, _) if name.id == "java.lang.String" =>
        Some(Seq(PyTypeCheck(PyUnicodeCheckDecl)))

      case nir.Type.Ref(name, _, _) if name.id == "java.lang.Boolean" =>
        Some(Seq(PyTypeCheck(PyBoolCheckDecl)))

      case nir.Type.Ref(name, _, _)
          if Set("java.lang.Byte", "java.lang.Short", "java.lang.Integer", "java.lang.Long").contains(name.id) =>
        Some(Seq(PyTypeCheck(PyLongCheckDecl)))

      case nir.Type.Ref(name, _, _) if Set("java.lang.Float", "java.lang.Double").contains(name.id) =>
        Some(Seq(PyTypeCheck(PyFloatCheckDecl)))

      // scala.Any / java.lang.Object accepts any Python object.
      case nir.Type.Ref(name, _, _) if name.id == "java.lang.Object" =>
        None

      case nir.Type.Ref(name, _, _) =>
        // val x = meta.rtti(name.id).const
        meta.classes.find(cls => cls.name == name) match {
          case Some(value) => {
            val rtti = meta.rtti(value).const
            Some(Seq(RttiCheck(rtti)))
          }
          case None => {
            // println(s" [!!!] Couldn't find class ${name.id}")
            None
          }
        }

      case nir.Type.Array(ty, nullable) =>
        None

      case other =>
        // println(s"Python overload dispatch does not yet support parameter type ${other.show}")
        None
      // throw new UnsupportedOperationException(
      //   s"Python overload dispatch does not yet support parameter type ${other.show}"
      // )
    }

    private def pythonOverloadDispatcherFor(
        cls: linker.Class,
        pythonName: String,
        overloads: Seq[linker.Method]
    )(implicit meta: Metadata): Seq[nir.Defn.Define] = {

      val concreteOverloads =
        overloads
          .filter(_.isConcrete)
          .sortBy(m => (pythonArity(m), -computeSpecificity(m), m.name.sig.mangle))

      if (concreteOverloads.isEmpty)
        throw new IllegalArgumentException(
          s"No concrete Scala overloads for ${cls.name}.$pythonName"
        )

      val arities = concreteOverloads.map(m => m -> pythonArity(m))

      val callbackTy = nir.Type.Function(Seq(nir.Type.Ptr, nir.Type.Ptr), nir.Type.Ptr)

      // Resolve linker metadata to the original NIR definitions.
      val callbacks = arities.map {
        case (method, arity) =>
          val target =
            definesByName.getOrElse(
              method.name,
              throw new IllegalStateException(s"No NIR definition found for ${method.name}")
            )

          val callbackName = pythonOverloadCallbackName(cls, pythonName, method)
          val callbackDef = pythonCallbackForTarget(target, callbackName)

          (arity, callbackName, callbackDef, method)
      }

      implicit val fresh: nir.Fresh = nir.Fresh()

      val entry = fresh()
      val noMatch = fresh()

      val self = nir.Val.Local(fresh(), nir.Type.Ptr)
      val args = nir.Val.Local(fresh(), nir.Type.Ptr)
      val argc = nir.Val.Local(fresh(), nir.Type.Size)

      val insts = mutable.ArrayBuffer.empty[nir.Inst]

      // CPython METH_VARARGS entry point: (self, args_tuple) -> PyObject*.
      insts += nir.Inst.Label(entry, Seq(self, args))

      insts += nir.Inst.Let(
        argc.id,
        nir.Op.Call(PyTupleSizeSig, nir.Val.Global(PyTupleSizeName, nir.Type.Ptr), Seq(args)),
        nir.Next.None
      )

      def cCall(decl: nir.Defn.Declare, args: Seq[nir.Val]): nir.Val.Local = {
        val call = nir.Op.Call(decl.ty, nir.Val.Global(decl.name, nir.Type.Ptr), args)
        val result = nir.Val.Local(fresh(), call.resty)
        insts += nir.Inst.Let(result.id, call, nir.Next.None)
        result
      }

      def emitPythonPredicate(arg: nir.Val.Local, predicateDecl: nir.Defn.Declare): nir.Val = {
        val raw = cCall(predicateDecl, Seq(arg))

        // Turn the C int result into an NIR Bool.
        val condition = nir.Val.Local(fresh(), nir.Type.Bool)

        insts += nir.Inst.Let(
          condition.id,
          nir.Op.Comp(nir.Comp.Ine, nir.Type.Int, raw, nir.Val.Int(0)),
          nir.Next.None
        )

        condition
      }

      callbacks.zipWithIndex.foreach {
        case ((arity, callbackName, _, method), index) =>
          val selected = fresh()
          val isLast = index == callbacks.length - 1
          val next = if (isLast) noMatch else fresh()

          val condition = nir.Val.Local(fresh(), nir.Type.Bool)

          insts += nir.Inst.Let(
            condition.id,
            nir.Op.Comp(nir.Comp.Ieq, nir.Type.Size, argc, nir.Val.Size(arity.toLong)),
            nir.Next.None
          )

          // println(s"Creating ${callbackName.show} (${method.ty.args.map(p => p.show).mkString(", ")})")

          val checks =
            method.ty.args.zipWithIndex
              .flatMap {
                case (tpe, argIndex) =>
                  pythonPredicateFor(tpe).map(argIndex -> _)
              }
              .filter(_._1 != 0)

          if (checks.isEmpty) {
            insts += nir.Inst.If(condition, nir.Next(selected), nir.Next(next))
          } else {
            val invoke = fresh()

            insts += nir.Inst.If(condition, nir.Next(invoke), nir.Next(next))

            insts += nir.Inst.Label(invoke, Seq.empty)

            // val checksContainSelf = checks.exists(_._1 == 0)

            checks.zipWithIndex.foreach {
              case ((argIndex, predicates), checkIndex) =>
                // val arg = if (argIndex == 0) {
                //     self
                // } else {
                //     cCall(PyTupleGetItemDecl, Seq(args, nir.Val.Size((argIndex - 1).toLong)))
                // }

                if (argIndex != 0) {
                  // println(s"foxfox: ${argIndex}, (${(argIndex - 1).toLong})")
                  val arg = cCall(PyTupleGetItemDecl, Seq(args, nir.Val.Size((argIndex - 1).toLong)))

                  predicates.zipWithIndex.foreach {
                    case (predicate, predicateIndex) =>
                      val isLastCheck = checkIndex == checks.length - 1 && predicateIndex == predicates.length - 1
                      val pass = if (isLastCheck) selected else fresh()

                      predicate match {
                        case PyTypeCheck(predicateDecl) =>
                          // println(s"  ${argIndex}: ${predicateDecl.show} (idx: ${checkIndex})")
                          val matches = emitPythonPredicate(arg, predicateDecl)

                          insts += nir.Inst.If(matches, nir.Next(pass), nir.Next(next))
                        case LongRange(min, max) =>
                          val raw = cCall(PyLongAsLongLongDecl, Seq(arg))

                          // Turn the C int result into an NIR Bool.
                          val minCondition = nir.Val.Local(fresh(), nir.Type.Bool)
                          val maxCondition = nir.Val.Local(fresh(), nir.Type.Bool)
                          val condition = nir.Val.Local(fresh(), nir.Type.Bool)

                          insts += nir.Inst.Let(
                            minCondition.id,
                            nir.Op.Comp(nir.Comp.Sge, nir.Type.Int, raw, nir.Val.Long(min)),
                            nir.Next.None
                          )

                          insts += nir.Inst.Let(
                            maxCondition.id,
                            nir.Op.Comp(nir.Comp.Sle, nir.Type.Int, raw, nir.Val.Long(max)),
                            nir.Next.None
                          )

                          insts += nir.Inst.Let(
                            condition.id,
                            nir.Op.Bin(nir.Bin.And, nir.Type.Bool, minCondition, maxCondition),
                            nir.Next.None
                          )

                          insts += nir.Inst.If(condition, nir.Next(pass), nir.Next(next))
                        case RttiCheck(rtti) =>
                          val raw = cCall(CheckObjectTypeDecl, Seq(arg, rtti))

                          val condition = nir.Val.Local(fresh(), nir.Type.Bool)

                          insts += nir.Inst.Let(
                            condition.id,
                            nir.Op.Comp(nir.Comp.Ine, nir.Type.Int, raw, nir.Val.Int(0)),
                            nir.Next.None
                          )

                          insts += nir.Inst.If(condition, nir.Next(pass), nir.Next(next))
                      }

                      if (!isLastCheck)
                        insts += nir.Inst.Label(pass, Seq.empty)
                  }
                }

            }
          }

          insts += nir.Inst.Label(selected, Seq.empty)

          val result = nir.Val.Local(fresh(), nir.Type.Ptr)

          insts += nir.Inst.Let(
            result.id,
            nir.Op.Call(callbackTy, nir.Val.Global(callbackName, nir.Type.Ptr), Seq(self, args)),
            nir.Next.None
          )

          insts += nir.Inst.Ret(result)

          if (!isLast)
            insts += nir.Inst.Label(next, Seq.empty)
      }

      // No overload matched: return NULL with a Python TypeError set.
      insts += nir.Inst.Label(noMatch, Seq.empty)

      val errorResult = nir.Val.Local(fresh(), nir.Type.Ptr)

      insts += nir.Inst.Let(
        errorResult.id,
        nir.Op.Call(
          PythonNoMatchingOverloadSig,
          nir.Val.Global(PythonNoMatchingOverloadName, nir.Type.Ptr),
          Seq.empty
        ),
        nir.Next.None
      )

      insts += nir.Inst.Ret(errorResult)

      val dispatcher =
        nir.Defn.Define(nir.Attrs.None, pythonCallbackName(cls, pythonName), callbackTy, insts.toSeq)

      pyGeneratedFunctions += dispatcher

      callbacks.map(_._3) :+ dispatcher
    }

    private def constantModules: Seq[Class] =
      meta.classes.filter { cls =>
        cls.isModule &&
        cls.allocated &&
        cls.isConstantModule
      }

    private def genPythonRttiInit()(implicit fresh: nir.Fresh): Seq[nir.Inst] = {
      if (!meta.usesPythonAbi) {
        return Seq()
      }

      val stringCalls =
        collectStringLiterals().map { stringValue =>
          nir.Inst.Let(
            nir.Op.Call(
              PySetTypeSig,
              PySetType,
              Seq(
                stringValue
              )
            ),
            nir.Next.None
          )
        }

      val moduleCalls =
        constantModules.map { cls =>
          val instance =
            nir.Val.Global(
              cls.name.member(nir.Sig.Generated("instance")),
              nir.Type.Ptr
            )

          val rtti = meta.rtti(cls).const

          nir.Inst.Let(
            nir.Op.Call(
              PySetTypeSig,
              PySetType,
              Seq(
                instance,
                rtti
              )
            ),
            nir.Next.None
          )
        }

      stringCalls ++ moduleCalls
    }

    def genClassMetadata(): Unit = {
      meta.classes.foreach { cls =>
        genPythonSlots(cls)

        val rtti = meta.rtti(cls)
        val pos = cls.position
        buf += nir.Defn.Var(nir.Attrs.None, rtti.name, rtti.struct, rtti.value)(pos)
      }
    }

    def genTraitMetadata(): Unit = {
      meta.traits.foreach { trt =>
        val rtti = meta.rtti(trt)
        val pos = trt.position
        buf += nir.Defn.Var(nir.Attrs.None, rtti.name, rtti.struct, rtti.value)(pos)
      }
    }

    /* Generate set of instructions using common exception handling, generate method
     * would return 0 if would execute successfully exception and 1 in otherwise */
    private def withExceptionHandler(
        body: (() => nir.Next.Unwind) => Seq[nir.Inst]
    )(implicit fresh: nir.Fresh): Seq[nir.Inst] = {
      val exc = nir.Val.Local(fresh(), nir.Rt.Throwable)
      val handler, thread, ueh, uehHandler = fresh()

      def unwind(): nir.Next.Unwind = {
        val exc = nir.Val.Local(fresh(), nir.Rt.Throwable)
        nir.Next.Unwind(exc, nir.Next.Label(handler, Seq(exc)))
      }
      body(unwind) ++ Seq(
        nir.Inst.Ret(nir.Val.Int(0)),
        nir.Inst.Label(handler, Seq(exc)),
        nir.Inst.Let(
          thread,
          nir.Op.Call(JavaThreadCurrentThreadSig, nir.Val.Global(JavaThreadCurrentThread, nir.Type.Ptr), Seq()),
          nir.Next.None
        ),
        nir.Inst.Let(
          ueh,
          nir.Op.Call(
            JavaThreadGetUEHSig,
            nir.Val.Global(JavaThreadGetUEH, nir.Type.Ptr),
            Seq(nir.Val.Local(thread, JavaThreadRef))
          ),
          nir.Next.None
        ),
        nir.Inst.Let(
          fresh(),
          nir.Op.Call(
            RuntimeExecuteUEHSig,
            nir.Val.Global(RuntimeExecuteUEH, nir.Type.Ptr),
            Seq(nir.Val.Null, nir.Val.Local(ueh, JavaThreadUEHRef), nir.Val.Local(thread, JavaThreadRef), exc)
          ),
          nir.Next.None
        ),
        nir.Inst.Ret(nir.Val.Int(1))
      )
    }

    /* Generate class initializers to handle class instantiated using reflection */
    private def genClassInitializersCalls(
        unwind: () => nir.Next
    )(implicit fresh: nir.Fresh): Seq[nir.Inst] = {
      defns.collect {
        case defn @ nir.Defn.Define(_, name: nir.Global.Member, _, _, _) if name.sig.isClinit =>
          nir.Inst.Let(
            nir.Op.Call(
              nir.Type.Function(Seq.empty, nir.Type.Unit),
              nir.Val.Global(name, nir.Type.Ref(name.owner)),
              Seq.empty
            ),
            unwind()
          )(implicitly, defn.pos, implicitly)
      }
    }

    private def genGcInit(unwindProvider: () => nir.Next)(implicit fresh: nir.Fresh) = {
      def unwind: nir.Next = unwindProvider()

      Seq(
        // Init GC
        nir.Inst.Let(nir.Op.Call(InitSig, Init, Seq.empty), unwind)
      )
    }

//     private def genPyInit(unwindProvider: () => nir.Next)(implicit fresh: nir.Fresh) = {
//       if (!meta.usesPythonAbi) {
//         Seq()
//       } else {
//         def unwind: nir.Next = unwindProvider()
//
//         Seq(
//             nir.Inst.Let(nir.Op.Call(PyInitSig, PyInit, Seq.empty), unwind)
//         )
//       }
//     }

    /* Injects definition of library initializers that needs to be called, when using Scala Native as shared library.
     * Injects basic handling of exceptions, prints stack trace and returns non-zero value on exception or 0 otherwise */
    def genLibraryInit(): Unit = {
      implicit val fresh: nir.Fresh = nir.Fresh()

      buf += nir.Defn.Define(
        nir.Attrs.None.withIsExtern(true),
        LibraryInitName,
        LibraryInitSig,
        withExceptionHandler { unwindProvider =>
          Seq(nir.Inst.Label(fresh(), Nil)) ++
            genGcInit(unwindProvider) ++
            genClassInitializersCalls(unwindProvider) ++
            genPythonRttiInit() // introduce here python rtti initializer
        }
      )
    }

    def genMain(entry: nir.Global.Top): Unit = {
      validateMainEntry(entry)

      implicit val fresh = nir.Fresh()
      buf += nir.Defn.Define(
        nir.Attrs.None,
        MainName,
        MainSig,
        withExceptionHandler { unwindProvider =>
          val entryMainTy = nir.Type.Function(Seq(ObjectArray), nir.Type.Unit)
          val entryMainMethod =
            nir.Val.Global(entry.member(nir.Rt.ScalaMainSig), nir.Type.Ptr)

          val argc = nir.Val.Local(fresh(), nir.Type.Int)
          val argv = nir.Val.Local(fresh(), nir.Type.Ptr)
          val rt = nir.Val.Local(fresh(), Runtime)
          val arr = nir.Val.Local(fresh(), ObjectArray)

          def unwind = unwindProvider()
          Seq(nir.Inst.Label(fresh(), Seq(argc, argv))) ++
            genGcInit(unwindProvider) ++
            genClassInitializersCalls(unwindProvider) ++
            Seq(
              nir.Inst.Let(rt.id, nir.Op.Module(Runtime.name), unwind),
              nir.Inst.Let(
                arr.id,
                nir.Op.Call(RuntimeInitSig, RuntimeInit, Seq(rt, argc, argv)),
                unwind
              ),
              nir.Inst.Let(
                nir.Op.Call(entryMainTy, entryMainMethod, Seq(arr)),
                unwind
              ),
              nir.Inst.Let(nir.Op.Call(RuntimeOnShutdownSig, RuntimeOnShutdown, Seq(rt)), unwind)
            )
        }
      )
    }

    def genModuleAccessors(): Unit = {
      val LoadModuleSig = nir.Type.Function(
        Seq(nir.Type.Ptr, nir.Type.Ptr, nir.Type.Size, nir.Type.Ptr),
        nir.Type.Ptr
      )
      val LoadModuleDecl = nir.Defn.Declare(
        nir.Attrs.None.withIsExtern(true),
        extern("__scalanative_loadModule"),
        LoadModuleSig
      )
      val LoadModule = nir.Val.Global(LoadModuleDecl.name, nir.Type.Ptr)
      val useSynchronizedAccessors = meta.platform.isMultithreadingEnabled
      if (useSynchronizedAccessors) {
        buf += LoadModuleDecl
      }

      meta.classes.foreach { cls =>
        if (cls.isModule && cls.allocated) {
          val name = cls.name
          val clsTy = cls.ty

          implicit val fresh = nir.Fresh()
          implicit val pos = cls.position

          val entry = fresh()
          val existing = fresh()
          val initialize = fresh()

          val slot = nir.Val.Local(fresh(), nir.Type.Ptr)
          val self = nir.Val.Local(fresh(), clsTy)
          val cond = nir.Val.Local(fresh(), nir.Type.Bool)
          val alloc = nir.Val.Local(fresh(), clsTy)

          if (cls.isConstantModule) {
            val moduleTyName = name.member(nir.Sig.Generated("type"))
            val moduleTyVal = nir.Val.Global(moduleTyName, nir.Type.Ptr)
            val instanceName = name.member(nir.Sig.Generated("instance"))
            val instanceVal = nir.Val.StructValue(
              meta.pyImmortalHeader.toList ::: moduleTyVal :: meta.lockWordVals
            )
            // Needs to be defined as var, const does not allow to modify lock-word field
            val instanceDefn = nir.Defn.Var(
              nir.Attrs.None,
              instanceName,
              meta.layouts.ObjectHeader.layout,
              instanceVal
            )

            buf += instanceDefn
          } else {
            val initSig = nir.Type.Function(Seq(clsTy), nir.Type.Unit)
            val init = nir.Val.Global(name.member(nir.Sig.Ctor(Seq.empty)), nir.Type.Ptr)

            val loadName = name.member(nir.Sig.Generated("load"))
            val loadSig = nir.Type.Function(Seq.empty, clsTy)

            val selectSlot = nir.Op.Elem(
              nir.Type.Ptr,
              nir.Val.Global(moduleArrayName, nir.Type.Ptr),
              Seq(nir.Val.Int(meta.moduleArray.index(cls)))
            )

            /*  singlethreaded module load
             *  Uses simplified algorithm with lower overhead
             *  val instance = module[moduleId]
             *  if (instance != null) instance
             *  else {
             *    val instance = alloc
             *    module[moduleId] = instance
             *    moduleCtor(instance)
             *    instance
             *  }
             */
            def loadSinglethreadImpl: Seq[nir.Inst] = {
              Seq(
                nir.Inst.Label(entry, Seq.empty),
                nir.Inst.Let(slot.id, selectSlot, nir.Next.None),
                nir.Inst.Let(self.id, nir.Op.Load(clsTy, slot), nir.Next.None),
                nir.Inst.Let(
                  cond.id,
                  nir.Op.Comp(nir.Comp.Ine, nir.Rt.Object, self, nir.Val.Null),
                  nir.Next.None
                ),
                nir.Inst.If(cond, nir.Next(existing), nir.Next(initialize)),
                nir.Inst.Label(existing, Seq.empty),
                nir.Inst.Ret(self),
                nir.Inst.Label(initialize, Seq.empty),
                nir.Inst.Let(
                  alloc.id,
                  nir.Op.Classalloc(name, zone = None),
                  nir.Next.None
                ),
                nir.Inst.Let(nir.Op.Store(clsTy, slot, alloc), nir.Next.None),
                nir.Inst.Let(nir.Op.Call(initSig, init, Seq(alloc)), nir.Next.None),
                nir.Inst.Ret(alloc)
              )
            }

            /*  // Multithreading-safe module load
             *  val slot = modules.at(moduleId)
             *  return __scalanative_loadModule(slot, rtti, size, ctor)
             *
             *  Underlying C function implements the main logic of module initialization and synchronization.
             *  Safety of safe multithreaded initialization comes with the increased complexity and overhead.
             *  For single-threaded usage we use the old implementation
             */
            def loadMultithreadingSafeImpl: Seq[nir.Inst] = {
              val size = meta.layout(cls).size
              val rtti = meta.rtti(cls).const

              Seq(
                nir.Inst.Label(entry, Seq.empty),
                nir.Inst.Let(slot.id, selectSlot, nir.Next.None),
                nir.Inst.Let(
                  self.id,
                  nir.Op.Call(
                    LoadModuleSig,
                    LoadModule,
                    Seq(slot, rtti, nir.Val.Size(size), init)
                  ),
                  nir.Next.None
                ),
                nir.Inst.Ret(self)
              )
            }

            // Generate definition of module load function such as "module$G4load"
            // The callers will be generated while lowering "Op.Module", see "codegen/Lower.scala".
            val loadDefn = nir.Defn.Define(
              nir.Attrs.None.withInlineHint(
                if (useSynchronizedAccessors) nir.Attr.MayInline
                else nir.Attr.NoInline
              ),
              loadName,
              loadSig,
              if (useSynchronizedAccessors) loadMultithreadingSafeImpl
              else loadSinglethreadImpl
            )

            buf += loadDefn
          }
        }
      }
    }

    def genModuleArray(): Unit =
      buf +=
        nir.Defn.Var(
          nir.Attrs.None,
          moduleArrayName,
          meta.moduleArray.value.ty,
          meta.moduleArray.value
        )

    def genModuleArraySize(): Unit =
      buf +=
        nir.Defn.Const(
          nir.Attrs.None,
          moduleArraySizeName,
          nir.Type.Int,
          nir.Val.Int(meta.moduleArray.size)
        )

    private def tpe2arrayId(tpe: String): Int = {
      val clazz =
        reachabilityAnalysis
          .infos(nir.Global.Top(s"scala.scalanative.runtime.${tpe}Array"))
          .asInstanceOf[Class]

      meta.ids(clazz)
    }

    def genScanableTypesIds(): Unit = {
      // Ids of array types that can contain pointers
      for ((symbol, tpeName) <- Seq(
            (objectArrayIdName, "Object"),
            (blobArrayIdName, "Blob")
          )) {
        buf += nir.Defn.Const(
          nir.Attrs.None,
          symbol,
          nir.Type.Int,
          nir.Val.Int(tpe2arrayId(tpeName))
        )
      }
      // Boxed pointer can conain erased reference to objects
      val boxedPtrClass = reachabilityAnalysis.infos(nir.Rt.BoxedPtr.name).asInstanceOf[Class]
      buf += nir.Defn.Const(
        nir.Attrs.None,
        boxedPtrIdName,
        nir.Type.Int,
        nir.Val.Int(meta.ids(boxedPtrClass))
      )
    }

    def genWeakRefUtils(): Unit = {
      def addToBuf(name: nir.Global.Member, value: Int) =
        buf +=
          nir.Defn.Const(
            nir.Attrs.None,
            name,
            nir.Type.Int,
            nir.Val.Int(value)
          )

      val WeakReferenceClass = nir.Global.Top("java.lang.ref.WeakReference")
      val WeakReferenceGCReferent = WeakReferenceClass.member(
        nir.Sig.Field("_gc_modified_referent")
      )
      def weakRefClsInfo = reachabilityAnalysis.infos
        .get(WeakReferenceClass)
        .collect { case cls: Class if cls.allocated => cls }
      def weakRefReferentField =
        reachabilityAnalysis.infos
          .get(WeakReferenceGCReferent)
          .collect { case field: Field => field }

      val (weakRefIdsMin, weakRefIdsMax, modifiedFieldOffset) =
        weakRefClsInfo
          .zip(weakRefReferentField)
          .headOption
          .fold((-1, -1, -1)) {
            case (weakRef, weakRefReferantField) =>
              // if WeakReferences are being compiled and therefore supported
              val layout = meta.layout(weakRef)
              val gcModifiedFieldReferentIdx = layout
                .index(weakRefReferantField)
                .ensuring(
                  _ > 0,
                  "Runtime implementation error, no \"_gc_modified_referent\" field in java.lang.ref.WeakReference"
                )
              val gcModifiedFieldReferentOffset = layout.layout
                .tys(gcModifiedFieldReferentIdx)
                .offset

              (
                meta.ranges(weakRef).start,
                meta.ranges(weakRef).end,
                gcModifiedFieldReferentOffset.toInt
              )
          }
      addToBuf(weakRefIdsMaxName, weakRefIdsMax)
      addToBuf(weakRefIdsMinName, weakRefIdsMin)
      addToBuf(weakRefFieldOffsetName, modifiedFieldOffset)
    }

    def genArrayIds(): Unit = {
      val tpes = Seq(
        "Boolean",
        "Char",
        "Byte",
        "Short",
        "Int",
        "Long",
        "Float",
        "Double",
        "Object",
        "Blob"
      )
      val ids = tpes.map(tpe2arrayId).sorted

      // all the arrays have a common superclass, therefore their ids are consecutive
      val min = ids.head
      val max = ids.last
      if (ids != (min to max)) {
        throw new Exception(
          s"Ids for all known arrays ($tpes) are not consecutive!"
        )
      }

      buf += nir.Defn.Const(nir.Attrs.None, arrayIdsMinName, nir.Type.Int, nir.Val.Int(min))
      buf += nir.Defn.Const(nir.Attrs.None, arrayIdsMaxName, nir.Type.Int, nir.Val.Int(max))
    }

    private def validateMainEntry(entry: nir.Global.Top): Unit = {
      def fail(reason: String): Nothing =
        util.unsupported(s"Entry ${entry.id} $reason")

      val info = reachabilityAnalysis.infos.getOrElse(entry, fail("not linked"))
      info match {
        case cls: Class =>
          cls.resolve(nir.Rt.ScalaMainSig).getOrElse {
            fail(s"does not contain ${nir.Rt.ScalaMainSig}")
          }
        case _: Unavailable => fail("unavailable")
        case _              => util.unreachable
      }
    }
  }

  private object Impl {
    val rttiModule = nir.Global.Top("scala.scalanative.runtime.rtti$")

    val ObjectArray = nir.Type.Ref(nir.Global.Top("scala.scalanative.runtime.ObjectArray"))

    val Runtime = nir.Rt.Runtime
    val RuntimeInitSig = nir.Type.Function(Seq(Runtime, nir.Type.Int, nir.Type.Ptr), ObjectArray)
    val RuntimeInitName = Runtime.name.member(
      nir.Sig.Method("init", Seq(nir.Type.Int, nir.Type.Ptr, nir.Type.Array(nir.Rt.String)))
    )
    val RuntimeInit = nir.Val.Global(RuntimeInitName, nir.Type.Ptr)
    val RuntimeOnShutdownSig = nir.Type.Function(Seq(Runtime), nir.Type.Unit)
    val RuntimeOnShutdownName = Runtime.name
      .member(nir.Sig.Method("onShutdown", Seq(nir.Type.Unit)))
    val RuntimeOnShutdown = nir.Val.Global(RuntimeOnShutdownName, nir.Type.Ptr)

    val LibraryInitName = extern("ScalaNativeInit")
    val LibraryInitSig = nir.Type.Function(Seq.empty, nir.Type.Int)

    val MainName = extern("main")
    val MainSig = nir.Type.Function(Seq(nir.Type.Int, nir.Type.Ptr), nir.Type.Int)

    val JavaThread = nir.Global.Top("java.lang.Thread")
    val JavaThreadRef = nir.Type.Ref(JavaThread)

    val JavaThreadUEH = nir.Global.Top("java.lang.Thread$UncaughtExceptionHandler")
    val JavaThreadUEHRef = nir.Type.Ref(JavaThreadUEH)

    val JavaThreadCurrentThreadSig = nir.Type.Function(Seq(), JavaThreadRef)
    val JavaThreadCurrentThread = JavaThread.member(
      nir.Sig.Method("currentThread", Seq(JavaThreadRef), scope = nir.Sig.Scope.PublicStatic)
    )

    val JavaThreadGetUEHSig = nir.Type.Function(Seq(JavaThreadRef), JavaThreadUEHRef)
    val JavaThreadGetUEH = JavaThread.member(
      nir.Sig.Method("getUncaughtExceptionHandler", Seq(JavaThreadUEHRef))
    )

    val RuntimeExecuteUEHSig =
      nir.Type.Function(Seq(Runtime, JavaThreadUEHRef, JavaThreadRef, nir.Rt.Throwable), nir.Type.Unit)
    val RuntimeExecuteUEH = Runtime.name.member(
      nir.Sig.Method(
        "executeUncaughtExceptionHandler",
        Seq(JavaThreadUEHRef, JavaThreadRef, nir.Rt.Throwable, nir.Type.Unit)
      )
    )

    val InitSig = nir.Type.Function(Seq.empty, nir.Type.Unit)
    val InitDecl = nir.Defn.Declare(nir.Attrs.None, extern("scalanative_GC_init"), InitSig)
    val Init = nir.Val.Global(InitDecl.name, nir.Type.Ptr)

    val PyInitSig = nir.Type.Function(Seq.empty, nir.Type.Unit)
    val PyInitDecl = nir.Defn.Declare(nir.Attrs.None, extern("scalanative_Py_init"), PyInitSig)
    val PyInit = nir.Val.Global(PyInitDecl.name, nir.Type.Ptr)

    // val PySetTypeSig = nir.Type.Function(Seq(nir.Type.Ptr, nir.Type.Ptr), nir.Type.Int)
    val PySetTypeSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Int)
    val PySetTypeName = extern("scalanative_InitPySetType")
    val PySetTypeDecl = nir.Defn.Declare(nir.Attrs.None, PySetTypeName, PySetTypeSig)
    val PySetType = nir.Val.Global(PySetTypeDecl.name, nir.Type.Ptr)

    val CheckObjectTypeSig = nir.Type.Function(Seq(nir.Type.Ptr, nir.Type.Ptr), nir.Type.Int)
    val CheckObjectTypeName = extern("scalanative_checkObjectType")
    val CheckObjectTypeDecl = nir.Defn.Declare(nir.Attrs.None, CheckObjectTypeName, CheckObjectTypeSig)
    val CheckObjectType = nir.Val.Global(CheckObjectTypeDecl.name, nir.Type.Ptr)

    val moduleArrayName = extern("__modules")
    val moduleArraySizeName = extern("__modules_size")
    val objectArrayIdName = extern("__object_array_id")
    val blobArrayIdName = extern("__blob_array_id")
    val boxedPtrIdName = extern("__boxed_ptr_id")
    val weakRefIdsMaxName = extern("__weak_ref_ids_max")
    val weakRefIdsMinName = extern("__weak_ref_ids_min")
    val weakRefFieldOffsetName = extern("__weak_ref_field_offset")
    val registryOffsetName = extern("__weak_ref_registry_module_offset")
    val registryFieldOffsetName = extern("__weak_ref_registry_field_offset")
    val arrayIdsMinName = extern("__array_ids_min")
    val arrayIdsMaxName = extern("__array_ids_max")

    def extern(id: String): nir.Global.Member =
      nir.Global.Member(nir.Global.Top("__"), nir.Sig.Extern(id))
  }

  def depends(implicit platform: PlatformInfo): Seq[nir.Global] = {
    Seq(
      ObjectArray.name,
      Runtime.name,
      RuntimeInit.name,
      RuntimeOnShutdown.name,
      RuntimeExecuteUEH,
      JavaThread,
      JavaThreadCurrentThread,
      JavaThreadGetUEH,
      JavaThreadUEH
    )
  }

  object PythonHelper {

    private def cFunction(name: String, args: Seq[nir.Type], ret: nir.Type): nir.Defn.Declare =
      nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), extern(name), nir.Type.Function(args, ret))

    private def cFunction(name: String, sig: nir.Type.Function): nir.Defn.Declare =
      nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), extern(name), sig)

    val PyTupleGetItemSig = nir.Type.Function(Seq(nir.Type.Ptr, nir.Type.Size), nir.Type.Ptr)
    val PyTupleGetItemDecl = cFunction("PyTuple_GetItem", PyTupleGetItemSig)

    val PyErrOccurredSig = nir.Type.Function(Seq.empty, nir.Type.Ptr)
    val PyErrOccurredDecl = cFunction("PyErr_Occurred", PyErrOccurredSig)

    val PyLongAsLongLongSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Long)
    val PyLongAsLongLongDecl = cFunction("PyLong_AsLongLong", PyLongAsLongLongSig)

    val PyFloatAsDoubleSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Double)
    val PyFloatAsDoubleDecl = cFunction("PyFloat_AsDouble", PyFloatAsDoubleSig)

    val PyObjectIsTrueSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Int)
    val PyObjectIsTrueDecl = cFunction("PyObject_IsTrue", PyObjectIsTrueSig)

    val PyLongFromLongLongSig = nir.Type.Function(Seq(nir.Type.Long), nir.Type.Ptr)
    val PyLongFromLongLongDecl = cFunction("PyLong_FromLongLong", PyLongFromLongLongSig)

    val PyLongFromSsizeSig = nir.Type.Function(Seq(nir.Type.Size), nir.Type.Ptr)
    val PyLongFromSsizeDecl = cFunction("PyLong_FromSsize_t", PyLongFromSsizeSig)

    val PyLongFromVoidPtrSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Ptr)
    val PyLongFromVoidPtrDecl = cFunction("PyLong_FromVoidPtr", PyLongFromVoidPtrSig)

    val PyFloatFromDoubleSig = nir.Type.Function(Seq(nir.Type.Double), nir.Type.Ptr)
    val PyFloatFromDoubleDecl = cFunction("PyFloat_FromDouble", PyFloatFromDoubleSig)

    val PyBoolCheckSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Int)
    val PyBoolCheckDecl = cFunction("PyBool_Check_fn", PyBoolCheckSig)

    val PyLongCheckSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Int)
    val PyLongCheckDecl = cFunction("PyLong_Check_fn", PyLongCheckSig)

    val PyFloatCheckSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Int)
    val PyFloatCheckDecl = cFunction("PyFloat_Check_fn", PyFloatCheckSig)

    val PyUnicodeCheckSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Int)
    val PyUnicodeCheckDecl = cFunction("PyUnicode_Check_fn", PyUnicodeCheckSig)

    val PyBoolFromIntSig = nir.Type.Function(Seq(nir.Type.Int), nir.Type.Ptr)
    val PyBoolFromIntDecl = cFunction("scalanative_python_bool", PyBoolFromIntSig)

    val PyNoneSig = nir.Type.Function(Seq.empty, nir.Type.Ptr)
    val PyNoneDecl = cFunction("scalanative_python_none", PyNoneSig)

    val PyCheckArgCountSig = nir.Type.Function(Seq(nir.Type.Ptr, nir.Type.Size), nir.Type.Int)
    val PyCheckArgCountDecl =
      nir.Defn.Declare(nir.Attrs.None, extern("scalanative_py_check_arg_count"), PyCheckArgCountSig)
    val PyCheckArgCount = nir.Val.Global(PyCheckArgCountDecl.name, nir.Type.Ptr)

    val UnboxToPythonSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Ptr)
    val UnboxToPythonDecl = nir.Defn.Declare(nir.Attrs.None, extern("scalanative_unboxToPython"), UnboxToPythonSig)
    val UnboxToPython = nir.Val.Global(UnboxToPythonDecl.name, nir.Type.Ptr)

    val PyLongAsSsizeSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Size)
    val PyLongAsSsizeDecl = cFunction("PyLong_AsSsize_t", PyLongAsSsizeSig)

    val PyLongAsVoidPtrSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Ptr)
    val PyLongAsVoidPtrDecl = cFunction("PyLong_AsVoidPtr", PyLongAsVoidPtrSig)

    val PyTupleSizeName = extern("PyTuple_Size")
    val PyTupleSizeSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Size)
    val PyTupleSizeDecl = nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), PyTupleSizeName, PyTupleSizeSig)

    val PyIncRefName = extern("Py_IncRef")
    val PyIncRefSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Unit)
    val PyIncRefDecl = nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), PyIncRefName, PyIncRefSig)

    val PyXIncRefName = extern("scalanative_Py_XIncRef")
    val PyXIncRefSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Unit)
    val PyXIncRefDecl = nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), PyXIncRefName, PyXIncRefSig)

    val PyXDecRefName = extern("scalanative_Py_XDecRef")
    val PyXDecRefSig = nir.Type.Function(Seq(nir.Type.Ptr), nir.Type.Unit)
    val PyXDecRefDecl = nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), PyXDecRefName, PyXDecRefSig)

    val PythonNoMatchingOverloadName = extern("scalanative_python_no_matching_overload")
    val PythonNoMatchingOverloadSig = nir.Type.Function(Seq.empty, nir.Type.Ptr)
    val PythonNoMatchingOverloadDecl =
      nir.Defn.Declare(nir.Attrs.None.withIsExtern(true), PythonNoMatchingOverloadName, PythonNoMatchingOverloadSig)
  }

}
