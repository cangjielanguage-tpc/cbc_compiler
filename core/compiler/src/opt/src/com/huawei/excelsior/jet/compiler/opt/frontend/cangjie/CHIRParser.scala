/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.opt.frontend.cangjie

import com.huawei.excelsior.common.CodeHelpers.{notImplemented, shouldNotReachHere}
import com.huawei.excelsior.jet.assembler.{AsmType, Width}
import com.huawei.excelsior.jet.compiler.{PreparationRequired, RTSProc, Stage, StatsKind}
import com.huawei.excelsior.jet.compiler.abi.ABI
import com.huawei.excelsior.jet.compiler.bytecode.{ArithOp, BytecodePosition}
import com.huawei.excelsior.jet.compiler.cangjie.CHIRVTable
import com.huawei.excelsior.jet.compiler.chir.CHIR.Attribute
import com.huawei.excelsior.jet.compiler.chir.{CHIR, CHIRFloatExpHelperGenerator, CHIRLoader, CHIRResolver}
import com.huawei.excelsior.jet.compiler.ir.{BytecodeOffset, ColumnNumber, LineNumber}
import com.huawei.excelsior.jet.compiler.opt.ir.{CheckLevels, ConstBranchElimination, Universe}
import com.huawei.excelsior.jet.compiler.opt.ir.nodes.HLIRNodes
import com.huawei.excelsior.jet.compiler.opt.middle.patterns.Arrays
import com.huawei.excelsior.jet.compiler.opt.middle.{ContextTypesRecalculation, DCEComponent, UCEComponent}
import com.huawei.excelsior.jet.compiler.options.BoolOption.{ContextTypesInParsing, DetailedParsingLogs, FailArrayAcquireRawData, PackageInitFromMain}
import com.huawei.excelsior.jet.compiler.symlevel.MethodType.SpecialParameter
import com.huawei.excelsior.jet.compiler.symlevel.SignatureType.{AddrUInt, CangjieEnumWrapper, fromSymType}
import com.huawei.excelsior.jet.compiler.symlevel.{CallConv, CallKind, CangjieFieldReference, Field, InstantiatedMethodReference, Method, MethodReference, MethodSignature, MethodType, SignatureType, ClassType as SymClassType, MethodReferenceAccessKind as MAK, Type as SymType}
import com.huawei.excelsior.jet.compiler.symlevel.Type.{asClassType, asClassTypeOpt}
import com.huawei.excelsior.jet.util.ScalaCollections.*
import com.huawei.excelsior.jet.util.{Closure, Numbering, ScalaCollections}

import scala.collection.mutable
import com.huawei.excelsior.jet.compiler.symlevel.MethodType.SpecialParameter.GenericFuncParams
import com.huawei.excelsior.jet.compiler.types.CompiledType
import com.huawei.excelsior.jet.compiler.types.ReferenceTypes.ReferenceType

import scala.annotation.tailrec


trait CHIRParser
  extends UCEComponent
     with ConstBranchElimination
     with CangjieParsingCleanup
     with CHIRIntrinsics
     with DCEComponent
     with HLIRNodes
     with ContextTypesRecalculation
     with Arrays { self: Universe =>

  def loadCHIRMethod(method: Method, args0: Seq[Node]): RTPartsInfo = stage(Stage.LoadCHIR) {
    val args = args0
    val (ret, message) = method match {
      case _ if method.isMutWrapper => (loadMutWrapper(method, args), "after load mut wrapper")
      case _ => (loadNormal(method, args), "after load normal")
    }

    dbgPrinter.debugNodes(message)
    dbgPrinter.debugGraphs(message)
    currentScope.setResult(ret)

    RTPartsInfo(isDirtyForClassGC = false)
  }

  private def convertRecord(tpe: Type, n: Node): Node = (n.tpe, tpe) match {
    case (from, to) if from == to => n

    case (RecordAddrType(x), RecordAddrType(y)) if x.isArraySliceLike && y.isArraySliceLike => n

    case (from: RecordAddrType, to: RecordAddrType) =>
      // Such casts can happen when the same record is instantiated in different packages with different mangled names.
      // TODO: check actual layout of records or better -- prohibit such casts at all
      assert(from.sigType.isInstanceOf[SignatureType.Tuple] || to.sigType.isInstanceOf[SignatureType.Tuple] ||
        from.sigType.isInstanceOf[SignatureType.PackedTuple] || to.sigType.isInstanceOf[SignatureType.PackedTuple] ||
        from.sigType.getRawObjectSize == to.sigType.getRawObjectSize, s"inconsistent record type size: cast $from -> $to")
      ReinterpretCast(from, to)(n)

    case (from @ (_: RecordAddrType | AddrType), to @ (_: RecordAddrType | AddrType)) =>
      // Such casts are needed to convert @C structs to/from C pointers.
      ReinterpretCast(from, to)(n)

    case _ => n
  }

  private def withRecordConversion[T](action: => T): T = {
    Node.withImplicitArgConversion(convertRecord) {
      action
    }
  }

  private def loadMutWrapper(method: Method, args: Seq[Node]): Return = {
    val Some(source, idx) = method.getCHIRDef
    implicit val resolver: CHIRResolver = CHIRLoader(source.toString).getResolver(env)
    implicit val pkg: CHIR.Package = resolver.pkg

    // Mut wrapper C.foo is a wrapper around method C.foo$withoutTI
    // but with boxed receiver argument instead of mut pair or single record
    // receiver in C.foo$withoutTI.
    //
    // Note: wrapped method may not be "mut" with mut pair as receiver,
    //       despite what the name "mut wrapper" might suggest.
    currentScope.inState(entryBlock, entryBlock) {
      val declType = method.getDeclaringClass
      val wrappedMethod = declType.findDeclaredMethodOrNull(xstr(resolver.mutWithoutTI(method.getName)), method.getSignature)
      assert(wrappedMethod != null)

      val rcvBoxed = args(method.getReceiverArgIdx)
      val nonRcvArgs = args.drop(method.getReceiverArgIdx + 1)

      val sret = if (method.hasRetByValParameter) {
        args.headOption
      } else {
        None
      }

      val (mutObject, rcvType, mak) = if (wrappedMethod.isCangjieMut) {
        assert(wrappedMethod.getMutRecordArgIdx == method.getReceiverArgIdx)
        (Some(rcvBoxed), wrappedMethod.getMutRecordType, MAK.MUT)
      } else {
        assert(wrappedMethod.getReceiverArgIdx == method.getReceiverArgIdx)
        (None, wrappedMethod.getParamType(wrappedMethod.getReceiverArgIdx), MAK.SPECIAL)
      }

      val payload = UnboxLea(rcvType)(rcvBoxed)

      val refType = rcvType
      val target = new MethodReference(wrappedMethod, mak, CompiledType(refType))
      val call = Invoke(target)(sret.toSeq ++ Seq(payload) ++ mutObject.toSeq ++ nonRcvArgs: _*)

      val retType = method.getReturnType
      val retVal = if (retType.isZST) {
        Void()
      } else {
        call
      }
      val ret = Return.proto(ValueType(retType))(retVal)

      dbgPrinter.debugCFG("CFG after parsing")
      dbgPrinter.debugGraphs("CFG after parsing")

      checkGraphConsistency(CheckLevels.Important, cfg)
      checkIRConsistency(CheckLevels.Important)

      ret
    }
  }

  private def loadNormal(method: Method, args: Seq[Node]): Return = {
    val Some(source, idx) = method.getCHIRDef
    implicit val resolver: CHIRResolver = CHIRLoader(source.toString).getResolver(env)
    implicit val pkg: CHIR.Package = resolver.pkg

    val func = pkg.function(idx)

    val debugState = mutable.ArrayBuffer.empty[CHIR.DebugLocation]
    def posFactory() = {
      BytecodePosition(
        offset = Option.when(debugState.nonEmpty)(debugState.size).getOrElse(BytecodeOffset.SYNTHETIC),
        lineNumber = debugState.lastOption.map(_.startLine.toInt).getOrElse(LineNumber.UNKNOWN),
        columnNumber = ColumnNumber.UNKNOWN,
        currentInlineContext)
    }

    stage(Stage.CangjieFunctionParsing) {
      val blockMap = withFreeUnreachableBlocks {
        makeCFG(method, func)
      }
      dbgPrinter.debugCFG("CFG after parsing")
      dbgPrinter.debugGraphs("CFG after parsing")

      checkGraphConsistency(CheckLevels.Important, cfg)
      checkIRConsistency(CheckLevels.Important)

      def convertNullAndProxy(tpe: Type, n: Node) = (n, n.tpe, tpe) match {
        case (_: AnyNull, EopType.Null, EopType.Plain | EopType.Eop(_)) => AnyNull(tpe)

        // Adjust type in case when target expects the rich value
        case (_: AnyNull, EopType.Plain, EopType.Eop(_)) => AnyNull(tpe)

        case (_: Proxy, EopType.Plain, EopType.Eop(_)) => ReinterpretCast(n.tpe, tpe)(n)
        case _ => n
      }

      Node.withImplicitArgConversion(convertNullAndProxy) {
        withRecordConversion {
          withPosFactory(posFactory) {
            CHIRInterpreter(method, func, blockMap, debugState).iterate()
          }
        }
      }
      dbgPrinter.debugNodes("All graph after BCP")
      dbgPrinter.debugGraphs("Graph after BCP")
    }

    resolveDerivedPtrProxies()
    resolveInoutParams()

    if (eliminateUnreachableCode()) {
      dbgPrinter.debugNodes("All graph after UCE")
    }
    // Cleanup proxies
    if (eliminateDeadCode()) {
      dbgPrinter.debugNodes("All graph after DCE")
    }

    for (n <- all[Abs]) {
      replaceByCode(n) {
        val arg = n.value
        val tpe = arg.tpe
        val zero = if tpe.isFloatingPointType then FloatingPointConst(tpe)(0) else IntegralConst(tpe)(0)
        val isNegative = If(Cmp(tpe, Condition.LT)(arg, zero))
        val b = BBlock(isNegative.trueExit, isNegative.falseExit)
        Phi(tpe)(b, Neg(tpe)(arg), arg)
      }
    }

    for (n <- all[ArrayBuiltInCopyTo]) {
      replaceByCode(n) {
        val arrayType = n.arrayType
        val idxTpe = n.srcStart.tpe

        val entryGoto = Goto()

        val loopBlock = BBlock(entryGoto)
        val idx = Phi.raw(idxTpe)(loopBlock, IntegralConst(idxTpe)(0))
        val loopContinue = If(Cmp(idxTpe, Condition.LT)(idx, n.len))

        val bodyBlock = BBlock(loopContinue.trueExit)
        val srcIdx = Add(n.srcStart, idx)
        val dstIdx = Add(n.dstStart, idx)
        val value = arrayGet(arrayType, n.src, srcIdx)
        arrayPut(arrayType, n.dst, dstIdx, value)
        val bodyGoto = Goto()

        loopBlock.addArg(bodyGoto)
        idx.addArg(Add(idx, IntegralConst(idxTpe)(1)))
        commit(idx)

        BBlock(loopContinue.falseExit)
      }
    }

    /** Generates following search loop:
      *
      * {{{
      * long idx;
      * for (idx = 0; idx < 32; idx++) {
      *   if (foundCond(idx)) {
      *     break;
      *   }
      * }
      * return idx;
      * }}}
      */
    def genVectorLoop32(foundCond: Node => Node): Node = {
      val entryGoto = Goto()
      val header = BBlock(entryGoto)
      val idx = Phi.raw(LongType)(header, LConst(0))
      val continue = If(Cmp(LongType, Condition.LT)(idx, LConst(32)))

      BBlock(continue.trueExit)
      val break = If(foundCond(idx))

      BBlock(break.falseExit)
      header.addArg(Goto())
      idx.addArg(Add(idx, LConst(1)))
      commit(idx)

      BBlock(break.trueExit, continue.falseExit)
      idx
    }

    for (n <- all[VectorCompare32]) {
      replaceByCode(n) {
        // Find first differing byte in two 32-byte raw array blocks, or 32 if equal.
        val arrayType = SignatureType.CangjieArray(SignatureType.UInt8)
        genVectorLoop32 { idx =>
          val a = arrayGet(arrayType, n.array1, Add(n.offset1, idx))
          val b = arrayGet(arrayType, n.array2, Add(n.offset2, idx))
          Cmp(IntType, Condition.NE)(a, b)
        }
      }
    }

    for (n <- all[VectorIndexByte32]) {
      replaceByCode(n) {
        // Find first matching byte in a 32-byte raw array block, or 32 if absent.
        val arrayType = SignatureType.CangjieArray(SignatureType.UInt8)
        genVectorLoop32 { idx =>
          val value = arrayGet(arrayType, n.array, Add(n.offset, idx))
          Cmp(IntType, Condition.EQ)(value, n.target)
        }
      }
    }

    assert(all[EnumCast].isEmpty, "there should be no alive EnumCast nodes after parsing")

    if (simplifyLocalVariables()) {
      dbgPrinter.debugNodes("All graph after local variables simplification")
      completeSSA()
      dbgPrinter.debugNodes("All graph after variables to SSA conversion")
    }


    // Must be done after all parsing optimizations that might accidentally remove this unified return (see JET-16162).
    val returnType = method.getReturnType
    val retValType = ValueType.fromSig(returnType, instantiateRich = true)
    val ret = unifyReturns(retValType)

    dbgPrinter.debugNodes("All graph after returns unification")

    ret
  }

  private class BlockMap {
    private val _blocks = mutable.LinkedHashMap.empty[CHIR.Block, Block]
    private val _blockVals = mutable.LinkedHashMap.empty[Block, CHIR.Block]

    def link(value: CHIR.Block, block: Block): Unit = {
      _blocks(value) = block
      _blockVals(block) = value
    }

    def apply(value: CHIR.Block): Block = _blocks(value)
    def apply(block: Block): CHIR.Block = _blockVals(block)

    def contains(block: Block): Boolean = _blockVals.contains(block)

    def iterator: Iterator[(CHIR.Block, Block)] = _blocks.iterator
    def blocks: Iterator[Block] = _blocks.valuesIterator
    def blockVals: Iterator[CHIR.Block] = _blocks.keysIterator
  }

  private def makeCFG(method: Method, func: CHIR.Func)(implicit pkg: CHIR.Package): BlockMap = {
    val bg = func.body.get

    // Create blocks
    val blockMap = new BlockMap
    for (v <- bg.blocks) {
      val b = if (v.isLandingPadBlock) {
        val handler = XBlock()
        Catch(handler)
        handler
      } else {
        BBlock()
      }
      blockMap.link(v, b)
    }

    // Create block ends
    for ((bv, b) <- blockMap.iterator) {

      def succBlocks(t: CHIR.HasSuccessors): Seq[Block] = {
        t.successors.map(blockMap.apply)
      }

      def goto(t: CHIR.Goto): Unit = {
        val end = Goto(b, b)
        succBlocks(t) foreach (_ addArg end)
      }

      def branch(t: CHIR.Branch): Unit = {
        val end = If(b, b, Proxy(ConditionType)(b))
        val Seq(trueBlock, falseBlock) = succBlocks(t)
        trueBlock addArg end.trueExit
        falseBlock addArg end.falseExit
      }

      def multiBranch(v: CHIR.MultiBranch): Unit = {
        val end = Switch(v.caseValues.map(_.toInt))(b, b, Proxy(IntType)(b))
        for ((exit, target) <- end.exits zip succBlocks(v)) {
          target addArg exit
        }
      }

      def exit(): Unit = {
        val retType = ValueType.fromSig(method.getReturnType) // FIXME: EOPs
        Return(b, b, Proxy(retType)(b))
      }

      def exceptGoto(t: CHIR.HasSuccessors): Unit = {
        val anchor = HandlerAnchor(b)
        val end = Goto(anchor, b)
        val Seq(target: BBlock, handler: XBlock) = succBlocks(t)
        target addArg end
        handler addArg anchor.xpoint
      }

      def throwOp(t: CHIR.RaiseException): Unit = {
        var ctrl: ControlNode = b
        for (handler <- succBlocks(t)) {
          val anchor = HandlerAnchor(b)
          assert(handler.isInstanceOf[XBlock])
          handler addArg anchor.xpoint
          ctrl = anchor
        }
        Halt.empty()(ctrl, b)
      }

      bv.terminator match {
        case t: CHIR.Goto => goto(t)
        case _: CHIR.Exit => exit()
        case t: CHIR.RaiseException => throwOp(t)
        case t: (CHIR.TryApply |
          CHIR.TryInvoke |
          CHIR.TryIntrinsic |
          CHIR.TrySpawn |
          CHIR.TryNumericCast |
          CHIR.TryAllocate |
          CHIR.TryRawArrayAllocate |
          CHIR.TryUnary |
          CHIR.TryBinary) => exceptGoto(t)
        case t: CHIR.Branch => branch(t)
        case t: CHIR.MultiBranch => multiBranch(t)
      }
    }

    // Link prologue with entry block
    val chirEntryBlock = blockMap(bg.entryBlock)
    chirEntryBlock addArg Goto(entryBlock, entryBlock)

    blockMap
  }

  object ValueSig {
    def unapply(v: CHIR.Value)(implicit resolver: CHIRResolver) : Option[SignatureType] = 
      Some(resolver.typeSig(v match {
        case v: CHIR.GlobalVar => v.tpe
        case v: CHIR.LocalVar => v.tpe
        case v: CHIR.Parameter => v.tpe
        case v: CHIR.Func => v.tpe
      }))
  }

  private class CHIRInterpreter(method: Method, func: CHIR.Func, blockMap: BlockMap, debugState: mutable.ArrayBuffer[CHIR.DebugLocation])(implicit pkg: CHIR.Package, resolver: CHIRResolver) extends AbstractInterpreter {
    interpreter =>

    case class CatchProxy()
    private type StateValue = CHIR.Expression | CHIR.Parameter | CHIR.Value | CatchProxy

    private val entryBlockVal = func.body.get.entryBlock

    private val params = func.params

    private val catchProxy = CatchProxy()

    private val localValues = Numbering[StateValue](catchProxy +: (params ++ blockMap.blockVals.flatMap(_.expressions)))

    class State(private var locals: Array[NodeRef], _memory: NodeRef, _contextTypes: ContextTypesMap)
      extends Scope.State(null, _memory, _contextTypes) {

      protected type This = State

      override protected def forkImpl() =
        new State(locals, memory, if (contextTypes != null) contextTypes.clone() else null)

      override def makeUnreachableCopy() =
        new State(locals map (_ => NoValue()), memory, ContextTypesMap.Unreachable)

      def apply(x: StateValue): Node = {
        val v = x match {
          case x: CHIR.LocalVar => x.associatedExpr
          case x => x
        }
        v match {
          case f: CHIR.Func => valueOfFunc(f)
          case _ =>
            val i = localValues.number(v)
            locals(i).deref ensuring (_ != null)
        }
      }

      def update(x: StateValue, value: Node): Unit = {
        val v = x match {
          case x: CHIR.LocalVar => x.associatedExpr
          case x => x
        }
        assert(value != null)
        val i = localValues.number(v)
        if (locals(i) != value) {
          copyOnWrite()
          locals(i) = value
        }
      }

      override protected def copyOnWriteImpl(): Unit = {
        locals = locals.clone()
      }

      override def mergeFrom(block: Block, states: Seq[State], identity: Boolean)(mergeFunc: (Type, Seq[Node]) => Node): State = {
        assert(states forall (_.locals.length == this.locals.length))

        /** Merge sequence of values by computing merged value's type and
          * invoking merge function `doMerge` to do actual merge.
          * Handle special cases when
          * - values are incompatible and cannot be merged
          * - there are any dead values in the sequence
          * - all values are the same and merge function of same values is identity
          * Used to implement both `Phi` and `Proxy` creation.
          */
        def mergeValues(values: Seq[Node]): Node = {
          // TODO: remove copy-paste with VarProcessor.SSACompleter.State.mergeFrom and VMStates.VMState.mergeFrom
          assert(!(values contains null))
          val tpe = {
            val mergedType = values map (_.tpe) reduce (_ | _)
            // Pretend that result is TRef if all values are null.
            if (mergedType == EopType.Null) EopType.Plain else mergedType
          }
          ScalaCollections.uniqueValue(values) match {
            case None if tpe eq ValueType => Invalid // Incompatible types.
            case Some(value) if identity => value
            case _ => mergeFunc(tpe, values)
          }
        }

        if (!identity || states.exists(_.locals ne this.locals)) {
          this.copyOnWrite()
          for (i <- 0 until locals.length) {
            this.locals(i) = mergeValues(states map (_.locals(i).deref))
          }
        }

        super.mergeFrom(block, states, identity)(mergeFunc)
      }

      override def foreachPair(that: State)(action: (Node, Node) => Unit): Unit = {
        assert(this.locals.length == that.locals.length)

        for ((x, y) <- this.locals zip that.locals) action(x.deref, y.deref)

        super.foreachPair(that)(action)
      }
      
      def valueOfFunc(f: CHIR.Func): Node = {
        val declClass = f.declaringDef.flatMap(resolver.symType).map(asClassType).getOrElse(resolver.findClass(f.packageName).get)
        val isStatic = declClass.isCangjiePackage || f.attributes.contains(CHIR.Attribute.Static)
        val (sig, _, _, _) = resolver.functionSig(f.tpe, hasReceiver = !isStatic)
        val method = declClass.findDeclaredMethodOrNull(xstr(resolver.symName(f)), sig)
        assert(method != null, s"cannot find method for function value ${resolver.symName(f)}")
        if (method.isCangjieCFFIWrapper) {
          // TODO: support proper CFFI wrappers
          IntegralConst(AddrType)(0xBAADADD8)
        } else {
          assert(method.isCangjieForeign)
          SymbolAddress(method)
        }
      }
    }

    override protected def debug(msg: String): Unit = {
      if (env.enabled(DetailedParsingLogs)) {
        dbgPrinter.debugNodes("All graph after " + msg)
      }
    }

    // TODO: reduce copy-paste with VMStateInterpreter
    private def registerXCtrl(n: Node, state: State, handler: XBlock): Unit = {
      if (handler != null) n match {
        case sn: SpinalNode if sn.canThrow =>
          val xpoint = sn.xpoint
          handler.addArg(xpoint)

          val xstate = state.fork()
          xstate.memory = Invalid
          xstate.rewind(sn)
          xstate.add(xpoint)
          addXCtrl(xpoint, xstate)

        case _ =>
      }
    }

    protected def startInputState(b: Block) = {
      new State(
        Array.fill(localValues.order.size)(Invalid)
          // Set catchProxy to null...
          // This is the ugliest hack, but CHIR might have paths leading to GetException expression
          // on which there are literally no Catch nodes. However, it is somehow guaranteed
          // that dynamically uninitialized value never reaches these points using some pattern
          // generated by FE or some other bullshit like that.
          .updated(localValues.number(catchProxy), Null()),
        entryMemory,
        if (env.enabled(ContextTypesInParsing)) new ContextTypesMap() else null)
    }

    protected def interpret(block: Block, state: State): Block = {
      require(state != null)

      def processBlock(b: Block)(action: => Unit): Unit = {
        currentScope.inState(state) {
          withIdempotentDominance {
            state.add(b)
            b.blockEnd.inCtrl = null
            b.spineBackwardIsBroken = true

            // Here both memory and control dependencies become broken in this block.
            // Note that overall CFG remains valid, because block and its block end are still linked.
            // TODO: do not break IR and rework state so that it can keep this block together,
            //       while allowing insertion of new nodes in parsing and in insert code.

            action

            b.blockEnd.inCtrl = currentCtrl.asInstanceOf[UpperPoint]
            b.blockEnd.inMemory = currentMemory

            b.spineBackwardIsBroken = false
            checkConsistency(CheckLevels.Desirable)(Block.verifyBlockControlNums(b))

            if (state.contextTypes != null) {
              ContextTypesMap.setMapAt(block.blockEnd, state.contextTypes)
            }
          }
        }
      }

      def parseExpressionWithPosition(e: CHIR.Expression, block: Block, state: State): Unit = {
        e.debugLoc.foreach(debugState.addOne)
        parseExpression(e, block, state)
      }

      val anchor = block.outCtrl match {
        case anchor: HandlerAnchor => anchor
        case x => assert(x == block.blockEnd); null
      }

      block match {
        case block: XBlock => state(catchProxy) = block.catchNode
        case _ =>
      }

      if (block == entryBlock) { // Entry block
        processBlock(block) {
          parseEntryBlock(block, state)
        }
        block

      } else if (anchor != null) { // Block with handler
        val b = blockMap(block)
        val spine = b.nonTerminatorExpressions
        val terminator = b.terminator

        // In CHIR only terminator can throw exception and requires handler,
        // all expressions before it must not go to the same handler even if they can throw
        // from our IR perspective.
        //
        // Because of this we have to parse regular expressions in separate block
        // which does not have handler anchor, and parse terminator by itself in
        // dedicated handled block.
        val goto = Block.splitBefore(anchor)

        // Parse regular expressions
        processBlock(block) {
          for (e <- spine) {
            parseExpressionWithPosition(e, block, state)
          }
        }

        // Parse terminator in its own block
        val terminatorBlock = goto.target
        processBlock(terminatorBlock) {
          onCommit.withCallback(registerXCtrl(_, state, anchor.xHandler)) {
            state.add(anchor)
            parseExpressionWithPosition(terminator, terminatorBlock, state)
          }
        }

        // Remove anchor
        strikeOut(anchor)
        terminatorBlock

      } else { // Regular block
        processBlock(block) {
          for (e <- blockMap(block).expressions) {
            parseExpressionWithPosition(e, block, state)
          }
        }
        block
      }
    }

    // TODO: reduce copy-paste with VMStateInterpreter
    override protected def interpretEdge(blockExit: BlockExit, state: State): ControlNode = {
      if (state.contextTypes != null) {
        val filter = state.contextTypes.makeFilter(blockExit)
        if (filter != null) {
          val branchExit = blockExit.asInstanceOf[Branch.Exit] // Otherwise it cannot be filter exit
          if (filter.isRedundant) {
            ContextTypesStats.updateOnRedundantFilterRemove(filter)
            return replaceByGoto(branchExit)
          } else {
            state.contextTypes.appendFilter(filter)
            ContextTypesMap.setMapAt(branchExit, state.contextTypes)
          }
        }
      }
      blockExit
    }

    private def parseEntryBlock(block: Block, state: State): Unit = {
      // Prologue block
      assert(!blockMap.contains(block))

      // Fill params
      val (rcvOpt, args) = if (method.hasReceiverParameter || method.hasMutRecordParameter) {
        (Some(params.head), params.tail)
      } else {
        (None, params)
      }
      for (rcv <- rcvOpt) {
        val idx = if (method.hasReceiverParameter) method.getReceiverArgIdx else method.getMutRecordArgIdx
        val param = rootMethodParam(idx)
        val realParam = method.getParamType(idx) match {
          case SignatureType.Box(t: SignatureType.OptionLikeEnum) if t.someType.isTypeVariable => param
          case t: SignatureType.Box if !t.base.isVariableSizeType => UnboxLea(t.base)(param)
          case _ => param
        }
        state(rcv) = realParam
      }
      val chirParamStart = method.getMethodType.startSpecialParamsCount
      for ((p, i) <- args.zipWithIndex) {
        state(p) = rootMethodParam(i + chirParamStart)
      }
    }

    private def mathIntrinsic(kind: Java.Lang.MathIntrinsic, values: Seq[Node], argument: CHIR.Value): Node = {
      // Use the CHIR signature because Float16 operands are represented by
      // integer bits in the IR. Convert to the intrinsic's declared precision.
      val ValueSig(signature) = argument
      val asmType = signature.toAsm
      val intrinsicAsm = SignatureType.Primitive(kind.typeKind).toAsm
      if (asmType != intrinsicAsm) {
        val converted = values.map(value => ValueConvert(asmType, intrinsicAsm)(value))
        ValueConvert(intrinsicAsm, asmType)(MathIntrinsic(kind)(converted *))
      } else {
        MathIntrinsic(kind)(values *)
      }
    }

    private def unaryMathIntrinsic(kind: Java.Lang.MathIntrinsic, value: Node, argument: CHIR.Value): Node = {
      mathIntrinsic(kind, Seq(value), argument)
    }

    private def parseExpression(e: CHIR.Expression, block: Block, state: State): Unit = e match {
      case e: CHIR.Unary =>
        import SignatureType.*

        val sig = resolver.typeSig(e.resultTpe)

        def adjustRes(n: Node) = if (sig == Float16) ValueConvert(AsmType.F32, AsmType.F16)(n) else n

        def adjustArg(n: Node) = sig match {
          case Float16 =>
            ValueConvert(AsmType.F16, AsmType.F32)(n)
          case sig: SignatureType.Integral if sig.isShortIntegral =>
            BitFieldExtract(IntType, 0, sig.bits, signExtension = sig.signed, n)
          case _ =>
            n
        }

        val arg = adjustArg(state(e.operand))
        val tpe = if (sig == Float16) FloatType else arg.tpe
        assert(tpe != ValueType, arg)

        def adjustBool(n: Node): Node = {
          BitFieldExtract.BFX(tpe, 0, sig.toAsm.sizeInBits, signExtension = false, n)
        }

        val n = e.kind match {
          case CHIR.Unary.Kind.Neg => e.overflowStrategy match {
            case CHIR.OverflowStrategy.Wrapping => Neg(tpe)(arg)
            case CHIR.OverflowStrategy.Throwing => sig match {
              case _: Integral => CheckedUnary(tpe, sig.toAsm, CheckedUnary.Kind.Neg)(arg)
              case _ => Neg(tpe)(arg)
            }
            case CHIR.OverflowStrategy.Saturating =>
              // saturating neg == saturating sub from zero (clamps MIN to MAX, and unsigned values to zero)
              SaturatingOp(tpe, sig.toAsm.width, SaturatingOp.Kind.SUB, sig.toAsm.signed)(IntegralConst(tpe)(0), arg)
            case s => shouldNotReachHere(s"Unexpected overflow strategy $s")
          }
          case CHIR.Unary.Kind.Not => CondVal(negated = true)(Cmp(tpe, Condition.NE)(adjustBool(arg), IntegralConst(tpe)(0)))
          case CHIR.Unary.Kind.BitNot => Xor(arg, IntegralConst(tpe)(-1))
        }
        state(e) = adjustRes(n)

      case e: CHIR.Binary =>
        import SignatureType.*

        val ValueSig(sig) = e.leftOperand
        val ValueSig(rsig) = e.rightOperand
        val lraw = state(e.leftOperand)
        val rraw = state(e.rightOperand)

        val resSig = resolver.typeSig(e.resultTpe)

        def adjustRes(n: Node) = if (resSig == Float16) ValueConvert(AsmType.F32, AsmType.F16)(n) else n

        def adjustArg(n: Node, argSig: SignatureType) = argSig match {
          case Float16 =>
            ValueConvert(AsmType.F16, AsmType.F32)(n)
          case sig: SignatureType.Integral if sig.isShortIntegral =>
            BitFieldExtract(IntType, 0, sig.bits, signExtension = sig.signed, n)
          case _ =>
            n
        }

        val l = adjustArg(lraw, sig)
        val r = adjustArg(rraw, rsig)

        val tpe = if (sig == Float16) FloatType else l.tpe

        val n = (resSig: @unchecked) match {
          case Boolean =>
            val cv = if (sig == Unit) {
              e.kind match {
                case CHIR.Binary.Kind.Eq => True()
                case CHIR.Binary.Kind.NotEq => False()
                case x => shouldNotReachHere(s"unexpected unit binary comparison: ${e.kind}")
              }
            } else {
              val unsigned = sig match {
                case sig: Integral => !sig.signed
                case _ => false
              }
              // Note: Cangjie does not have "unordered" floating point comparisons
              val op = e.kind match {
                case CHIR.Binary.Kind.Lt => if (unsigned) Condition.ULT else Condition.LT
                case CHIR.Binary.Kind.Gt => if (unsigned) Condition.UGT else Condition.GT
                case CHIR.Binary.Kind.Le => if (unsigned) Condition.ULE else Condition.LE
                case CHIR.Binary.Kind.Ge => if (unsigned) Condition.UGE else Condition.GE
                case CHIR.Binary.Kind.Eq => Condition.EQ
                case CHIR.Binary.Kind.NotEq => Condition.NE
                case x => shouldNotReachHere(s"unexpected boolean binary expression: ${e.kind}")
              }
              Cmp(tpe, op)(l, r)
            }
            CondVal(cv)

          case resSig: FloatingPoint =>
            e.kind match {
              case CHIR.Binary.Kind.Add => Add(l, r)
              case CHIR.Binary.Kind.Sub => Sub(l, r)
              case CHIR.Binary.Kind.Mul => Mul(l, r)
              case CHIR.Binary.Kind.Div => FDiv(tpe)(l, r)
              case CHIR.Binary.Kind.Exp =>
                assert(sig == Float64 && resSig == Float64)
                val name = rsig match {
                  case Float64 => CHIRFloatExpHelperGenerator.float64PowerName
                  case Int64   => CHIRFloatExpHelperGenerator.float64PowerInt64Name
                  case _ => shouldNotReachHere(s"unexpected floating point exponent type: $rsig")
                }
                val target = resolver.findClass(pkg.name).get.findDeclaredMethodOrNull(xstr(name), null)
                callMethod(new MethodReference(target, MAK.STATIC), None, None, Float64,
                  Seq(Float64, rsig), Seq(l, r), None)
              case x => shouldNotReachHere(s"unexpected floating point binary expression: ${e.kind}")
            }

          case resSig: Integral =>
            assert(resSig == sig)
            val size = resSig.bits
            val signed = resSig.signed

            e.overflowStrategy match {
              case CHIR.OverflowStrategy.Wrapping | CHIR.OverflowStrategy.Na =>
                e.kind match {
                  case CHIR.Binary.Kind.Add => Add(l, r)
                  case CHIR.Binary.Kind.Sub => Sub(l, r)
                  case CHIR.Binary.Kind.Mul => Mul(l, r)
                  case CHIR.Binary.Kind.Div => DivisorCheck()(r); IDivRemOp(tpe, isUnsigned = !signed, isDiv = true)(l, r)
                  case CHIR.Binary.Kind.Mod => DivisorCheck()(r); IDivRemOp(tpe, isUnsigned = !signed, isDiv = false)(l, r)
                  case CHIR.Binary.Kind.LShift => Shift(ArithOp.LSL, l, BitFieldExtract.Truncate(r)) // TODO explicit overshift check in compiler or runtime
                  case CHIR.Binary.Kind.RShift =>
                    val op = if (sig.toAsm.isSigned) ArithOp.ASR else ArithOp.LSR // Cangjie has arithmetic shift in case of signed left operand
                    Shift(op, l, BitFieldExtract.Truncate(r)) // TODO explicit overshift check in compiler or runtime
                  case CHIR.Binary.Kind.And => And(l, r)
                  case CHIR.Binary.Kind.Or => Or(l, r)
                  case CHIR.Binary.Kind.Xor => Xor(l, r)
                  case CHIR.Binary.Kind.Exp => Pow(l, r)
                  case x => shouldNotReachHere(s"unexpected wrapping binary expression: ${e.kind}")
                }
              case CHIR.OverflowStrategy.Checked =>
                shouldNotReachHere("checked binary expression")
              case CHIR.OverflowStrategy.Throwing =>
                val width = sig.toAsm.width
                val larg = CheckedOp.normalizeArg(tpe, width, signed, l)
                val rarg = e.kind match {
                  case CHIR.Binary.Kind.LShift | CHIR.Binary.Kind.RShift =>
                    val countSig = rsig.asInstanceOf[Integral]
                    BitFieldExtract(tpe, 0, Math.min(countSig.bits, typeSizeInBits(tpe)), countSig.signed, r)
                  case _ => CheckedOp.normalizeArg(tpe, width, signed, r)
                }
                val normalizedArgs = Seq(larg, rarg)
                e.kind match {
                  case CHIR.Binary.Kind.Add => CheckedOp(tpe, width, CheckedOp.Kind.ADD, signed, method.isManaged)(normalizedArgs: _*)
                  case CHIR.Binary.Kind.Sub => CheckedOp(tpe, width, CheckedOp.Kind.SUB, signed, method.isManaged)(normalizedArgs: _*)
                  case CHIR.Binary.Kind.Mul => CheckedOp(tpe, width, CheckedOp.Kind.MUL, signed, method.isManaged)(normalizedArgs: _*)
                  case CHIR.Binary.Kind.Div => CheckedOp(tpe, width, CheckedOp.Kind.DIV, signed, method.isManaged)(normalizedArgs: _*)
                  case CHIR.Binary.Kind.Mod =>
                    e match {
                      // A user-level throwing mod (TryMod) cannot overflow: `min % -1 == 0`,
                      // only a zero divisor throws ArithmeticException, matching cjc. The pure
                      // mod binaries of the cbcengine-helper Arith bridge keep the overflow-
                      // raising lowering so that the generic checkedMod helper reports None
                      // for `min % -1`, like the cjc checkedMod intrinsic does.
                      case _: CHIR.TryBinary => DivisorCheck()(r); IDivRemOp(tpe, isUnsigned = !signed, isDiv = false)(normalizedArgs: _*)
                      case _ => lowerThrowingMod(tpe, width, signed, method.isManaged)(larg, rarg)
                    }
                  case CHIR.Binary.Kind.Exp => CheckedOp(tpe, width, CheckedOp.Kind.POW, signed, method.isManaged)(normalizedArgs: _*)
                  case CHIR.Binary.Kind.LShift => CheckedOp(tpe, width, CheckedOp.Kind.LSHIFT, signed, method.isManaged)(normalizedArgs: _*)
                  case CHIR.Binary.Kind.RShift => CheckedOp(tpe, width, CheckedOp.Kind.RSHIFT, signed, method.isManaged)(normalizedArgs: _*)
                  case CHIR.Binary.Kind.Or  => Or(l, r)
                  case CHIR.Binary.Kind.And => And(l, r)
                  case CHIR.Binary.Kind.Xor => Xor(l, r)
                  case x => shouldNotReachHere(s"unexpected throwing binary expression: ${e.kind}")
                }

              case CHIR.OverflowStrategy.Saturating =>
                val width = sig.toAsm.width
                val larg = SaturatingOp.normalizeArg(l.tpe, width, signed, l)
                val rarg = SaturatingOp.normalizeArg(r.tpe, width, signed, r)
                val kind = e.kind match {
                  case CHIR.Binary.Kind.Add    => SaturatingOp.Kind.ADD
                  case CHIR.Binary.Kind.Sub    => SaturatingOp.Kind.SUB
                  case CHIR.Binary.Kind.Mul    => SaturatingOp.Kind.MUL
                  case CHIR.Binary.Kind.Div    => SaturatingOp.Kind.DIV
                  case CHIR.Binary.Kind.Mod    => SaturatingOp.Kind.MOD
                  case CHIR.Binary.Kind.Exp    => assert(size == 64); SaturatingOp.Kind.POW
                  case CHIR.Binary.Kind.LShift => SaturatingOp.Kind.SHL
                  case CHIR.Binary.Kind.RShift => SaturatingOp.Kind.SHR
                  case x => shouldNotReachHere(s"unexpected saturating binary expression: ${x}")
                }
                if (e.kind == CHIR.Binary.Kind.Div || e.kind == CHIR.Binary.Kind.Mod) {
                  // A zero divisor throws (ArithmeticException); saturating
                  // division saturates `min / -1` instead of overflowing.
                  DivisorCheck()(r)
                }
                SaturatingOp(tpe, width, kind, signed)(larg, rarg)
            }
        }
        state(e) = adjustRes(n)

      case e: CHIR.Allocate =>
        val allocType = e.allocatedType
        val sig = resolver.typeSig(allocType)
        val n = if (sig.isTraceableReference) {
          allocType match {
            case t: CHIR.RefType =>
              // Uninitialized
              NoValue()

            case _ =>
              sig match {
                case _ if sig.isAbstractClass =>
                  Null()
                case sig: SignatureType.OptionLikeEnum =>
                  assert(sig.isNullableOption)
                  Null()
                case sig: SignatureType.InstantiatedReference if sig.isCangjieLambda =>
                  NewGeneric(sig)(loadTypeInfo(sig))
                case _ if sig.containsTypeVariables =>
                  NewGeneric(sig)(loadTypeInfo(sig))
                case _ =>
                  New(sig)()
              }
          }

        } else if (sig.isZST) {
          NoValue()

        } else if (sig.isTypeVariable) {
          // Uninitialized
          NoValue()

        } else if (sig.isPrimitive) {
          ZeroValueNode(ValueType.fromSig(sig))

        } else if (sig.isVariableSizeType) {
          NewGeneric(sig)(loadTypeInfo(sig))

        } else {
          assert(sig.isRecord)
          StackAlloc.Local(sig, workaroundForNonZeroedTraceableRecords = true)
        }
        state(e) = n

      case e: CHIR.RawArrayAllocate =>
        val len = state(e.size)
        val elemType = resolver.typeSig(e.elementType)
        val arrayType = SignatureType.CangjieArray(elemType)
        state(e) = if (arrayType.containsTypeVariables) {
          NewArrayGeneric(arrayType)(loadTypeInfo(arrayType), len)
        } else {
          NewArray(arrayType)(len)
        }

      case e: CHIR.GetElementRef =>
        val memBase = e.base
        val (mem, staticField) = memBase match {
          case v: CHIR.GlobalVar => (NoValue(), Some(staticFieldRef(v)))
          case _ => (state(memBase), None)
        }

        staticField match {
          case None =>
            nullCheck(mem)
          case Some(sf) =>
            val symRefType = asClassType(sf.refType)
            ensurePrepared(symRefType)
            packageInitCheck(symRefType)
        }

        val ValueSig(host) = memBase

        val fields = fieldChain(host, e.path, maybeBoxed = staticField.isEmpty && mem.tpe == TRefType)

        val lastField = FieldSeqOperation.lastRef(fields)
        val n = if (lastField.fieldType.isZST) {
          // do nothing
          Void()

        } else {
          staticField match {
            case None => GetFieldSeqRef(maybeDerivedPtrBase(mem), mem, fields*)
            case Some(sf) => GetStaticFieldSeqRef(DerivedPtr.Global(), sf +: fields*)
          }
        }
        state(e) = n

      case e: CHIR.StoreElementRef =>
        val memBase = e.location
        val arg = state(e.value)
        val (mem, staticField) = memBase match {
          case v: CHIR.GlobalVar => (NoValue(), Some(staticFieldRef(v)))
          case _ => (state(memBase), None)
        }

        staticField match {
          case None =>
            nullCheck(mem)
          case Some(sf) =>
            val symRefType = asClassType(sf.refType)
            ensurePrepared(symRefType)
            packageInitCheck(symRefType)
        }

        val ValueSig(host) = memBase

        if (host.isArray) {
          assert(e.path.size == 1)
          val idx = e.path.head
          arrayPut(host, mem, LConst(idx), arg)

        } else {
          val fields = fieldChain(host, e.path, maybeBoxed = staticField.isEmpty && mem.tpe == TRefType)

          val lastField = FieldSeqOperation.lastRef(fields)
          if (lastField.fieldType.isZST) {
            // do nothing
            NoValue()

          } else {
            writeBarrier()
            staticField match {
              case None =>
                if (!lastField.fieldType.isVariableSizeType && needsCopy(lastField.fieldType)) {
                  val addr = GetFieldSeqRef(maybeDerivedPtrBase(mem), mem, fields*)
                  copy(lastField.fieldType, addr, arg)
                } else {
                  StoreFieldSeq(maybeDerivedPtrBase(mem), mem, arg, fields*)
                }
              case Some(sf) =>
                if (!lastField.fieldType.isVariableSizeType && needsCopy(lastField.fieldType)) {
                  val addr = GetStaticFieldSeqRef(DerivedPtr.Global(), sf +: fields*)
                  copy(lastField.fieldType, addr, arg)
                } else {
                  StoreStaticFieldSeq(DerivedPtr.Global(), arg, sf +: fields*)
                }
            }
          }
        }

      case e: CHIR.Field =>
        val memBase = e.base
        val _mem = state(memBase)
        val staticField = memBase match {
          case v: CHIR.GlobalVar => Some(staticFieldRef(v))
          case _ => None
        }

        val (mem, host) = _mem match {
          case x: EnumCast =>
            // A boxed enum value (see the Box(enumType) in the cast creation) resolves its
            // fields against the unboxed enum; fieldChain re-wraps variable-size hosts
            // in Box for the field refs itself.
            val enumType = x.enumType match {
              case SignatureType.Box(b) => b
              case t                    => t
            }
            (x.base, enumType)
          case x =>
            val ValueSig(host) = memBase
            (x, host)
        }

        val chirPath = e.path

        host match {
          case _: SignatureType.PrimitiveBasedEnum => shouldNotReachHere(host)

          // A zero-sized enum has no tag field in memory, but cjc still emits `Field(e, 0)`
          // (the tag read) in e.g. pattern matching, and it survives at O0 even when the
          // value is never used afterwards. The tag of a zero-sized enum is always 0.
          case _: SignatureType.ZeroSizedEnum =>
            val res = chirPath match {
              case Seq(0) => IConst(0)
            }
            state(e) = res

          case host: SignatureType.OptionLikeEnum if host.isNullableOption =>
            val res = chirPath match {
              case Seq(0) =>
                val nullIsZeroTag = host.info.constructors.head.params.isEmpty
                val cond = if (nullIsZeroTag) Condition.NE else Condition.EQ
                CondVal(Cmp(TRefType, cond)(mem, Null()))
              case Seq(1) =>
                mem
            }
            state(e) = res

          case host: SignatureType.OptionLikeEnum if host.someType.isTypeVariable =>
            val res = chirPath match {
              case Seq(0) => OptionTagGeneric(host)(loadTypeInfo(host.someType), mem)
              case Seq(1) => OptionPayloadGeneric(host)(loadTypeInfo(host.someType), loadTypeInfo(host), mem)
            }
            state(e) = res

          case host: SignatureType.UnionBasedEnum =>
            val res = chirPath match {
              case Seq(0) =>
                val tupleType = SignatureType.PackedTuple(Seq(SignatureType.UInt32))
                LoadFieldSeq(
                  maybeDerivedPtrBase(mem),
                  ReinterpretCast(ValueType(host), ValueType(tupleType))(mem),
                  ConstIndexFieldReference(0, tupleType, SignatureType.UInt32)
                )
            }
            state(e) = res

          case _ =>
            staticField match {
              case None =>
                nullCheck(mem)
              case Some(sf) =>
                val symRefType = asClassType(sf.refType)
                ensurePrepared(symRefType)
                packageInitCheck(symRefType)
            }

            val fields = fieldChain(host, chirPath, maybeBoxed = staticField.isEmpty && mem.tpe == TRefType)

            val lastField = FieldSeqOperation.lastRef(fields)
            val n = if (lastField.fieldType.isZST) {
              // do nothing
              Void()

            } else {
              val shouldCopy = !lastField.fieldType.isVariableSizeType && needsCopy(lastField.fieldType)
              val valueOrMem = staticField match {
                case None =>
                  if (shouldCopy) {
                    GetFieldSeqRef(maybeDerivedPtrBase(mem), mem, fields*)
                  } else {
                    LoadFieldSeq(maybeDerivedPtrBase(mem), mem, fields*)
                  }
                case Some(sf) =>
                  if (shouldCopy) {
                    GetStaticFieldSeqRef(DerivedPtr.Global(), sf +: fields*)
                  } else {
                    LoadStaticFieldSeq(DerivedPtr.Global(), sf +: fields*)
                  }
              }
              if (shouldCopy) {
                val local = StackAlloc.Local(lastField.fieldType)
                copy(lastField.fieldType, local, valueOrMem)
                local
              } else {
                valueOrMem
              }
            }
            state(e) = n
        }

      case e: CHIR.Apply => e.callee match {
        case func: CHIR.Func => // Direct call
          val func = e.callee.asInstanceOf[CHIR.Func]
          val thisType = e.thisType.map(resolver.typeSig)
          val declClass = func.declaringDef
            .flatMap(resolver.symType)
            .map(asClassType)
            .getOrElse(resolver.findClass(func.packageName).get)

          val declType = thisType.filter(t => t.isRecord || t.isReference || t.isEnum) match {
            case Some(_) if declClass.isCangjieExtend =>
              SignatureType.fromSymType(declClass)
            case Some(t) =>
              if (func.attributes.contains(Attribute.Static)) {
                t
              } else {
                val argType = resolver.typeSig(e.thisArg match {
                  case arg: CHIR.LocalVar => arg.tpe
                  case arg: CHIR.GlobalVar => arg.tpe
                  case arg: CHIR.Parameter => arg.tpe
                })
                assert(asClassType(argType) == declClass, s"$argType != $declClass")
                argType
              }
            case _ => SignatureType.fromSymType(declClass)
          }

          val refType = (Iterator(declType) ++ resolver.collectSuperTypes(declType)).find(t => asClassType(t) == declClass).get

          val name = resolver.symName(func)
          val _target = calcMethodRef(declClass, refType, name, func)

          // TODO: add instantiated type parameters to base MethodReference
          val lparams = e.instantiatedTypeArgs.map(resolver.typeSig)
          var target = if (lparams.nonEmpty) {
            _target.toInstantiatedMethodReference(lparams, refType)
          } else {
            _target
          }
          val argVals = e.args
          val outerType = if (asClassType(refType).isCangjieExtend) thisType else Some(refType)

          val args = argVals match {
            case Seq(gv: CHIR.GlobalVar, rest: _*) =>
              GetStaticFieldSeqRef(DerivedPtr.Global(), staticFieldRef(gv)) +: rest.map(state.apply)
            case _ =>
              argVals.map(state.apply)
          }
          val paramTypes = argVals.map {
            case ValueSig(sig) => sig
          }

          if (func.tpe.hasVarArg) {
            val namedCount = target.methodType.parameterCount
            val mt = target.methodType
            target = target.withMethodType(mt.copy(
              signature = mt.signature.copy(parameterTypes = mt.signature.parameterTypes.toSeq ++ paramTypes.drop(namedCount)),
              callConv = CallConv.CCALL,
              isVarArgs = true,
              firstVarArg = namedCount))
          }

          val retType = resolver.typeSig(e.resultTpe)
          val call = callMethod(target, outerType, thisType, retType, paramTypes, args, None)

          for (a <- args) ReinterpretCast.skip(a) match {
            case p: InoutParam =>
              val ValueSig(sig) = p.chirArg
              if (sig.isPrimitive && !sig.isZST && !isInMemory(state(p.chirArg))) {
                state(p.chirArg) = LoadMemory(sig.toAsm, sig, atomic = false)(p)
              }
            case _ =>
          }

          state(e) = call

        case _ => // Indirect call
          val (calleeVal, argVals) = (e.callee, e.args)
          val retType = resolver.typeSig(e.resultTpe)
          val paramTypes = argVals.map { case ValueSig(sig) => sig }
          val mt = MethodType(MethodSignature(retType, paramTypes), CallConv.CCALL, CallKind.CJ_CFUNC, MethodType.SpecialParamSet(), false)
          val args = argVals.map(state.apply)
          val call = Call(new MethodReference(mt, MAK.STATIC))(state(calleeVal) +: args: _*)
          state(e) = call
      }

      case e: CHIR.Invoke =>
        val methodArgVal = e.callee
        val argVals = e.args

        val isStatic = e.thisArg match {
          case x: CHIR.LocalVar =>
            x.associatedExpr match {
              case _: (CHIR.GetRTTI | CHIR.GetRTTIStatic) => true
              case _ => false
            }
          case _ => false
        }

        val (thisTypeArgVal, sourceArgVals) = if (isStatic) {
          (argVals.headOption, argVals.tail)
        } else {
          (None, argVals)
        }
        val thisTypeInfo = thisTypeArgVal.map(state.apply)

        val retType = resolver.typeSig(e.resultTpe)
        val isigParams = sourceArgVals map {
          case ValueSig(sig) => sig
        }

        val symName = resolver.symName(methodArgVal)
        val (name, altName) = methodArgVal match {
          case f: CHIR.Func if resolver.isOverflowOperator(f) =>
            // Mirrors logic for vtable names in cjc
            val aname = e.overflowStrategy match {
              case CHIR.OverflowStrategy.Throwing => s"~$symName"
              case CHIR.OverflowStrategy.Wrapping => s"&$symName"
              case _ => s"%$symName"
            }
            (symName, Some(aname))
          case _ => (symName, None)
        }
        val (gsig, _, _, _) = resolver.functionSig(methodArgVal.tpe, hasReceiver = !isStatic)

        def boxTypeVar(g: SignatureType, i: SignatureType): SignatureType = g match {
          case g: SignatureType.LocalTypeVariable => g
          case g: SignatureType.ClassTypeVariable =>
            if (!i.isTypeVariable && (!i.isReference || i.isInstanceOf[SignatureType.OptionLikeEnum])) SignatureType.Box(i)
            else i
          case _ => i
        }

        val isig = MethodSignature(retType, isigParams.drop(if (isStatic) 0 else 1))
        val sig = MethodSignature(boxTypeVar(gsig.returnType, isig.returnType), gsig.parameterTypes.zip(isig.parameterTypes).map(boxTypeVar.tupled))

        val lparams = e.instantiatedTypeArgs.map(resolver.typeSig)

        val (thisType, vtableTypes) = CHIR.RefType.skip(e.thisType) match {
          case CHIR.BuiltinType.This =>
            val c = rootMethod.getDeclaringClass
            val sig = if (c.isCangjieExtend) {
              c.getCangjieExtendInfo
            } else {
              // FIXME: erasure
              fromSymType(c)
            }
            (sig, Seq(sig))

          case t: CHIR.GenericType =>
            val bounds = t.upperBounds.map(resolver.typeSig)
            val v = if (isStatic) thisTypeArgVal.get else sourceArgVals.head
            val ValueSig(sig) = v
            (sig, bounds)

          case t =>
            val sig = resolver.typeSig(t)
            (sig, Seq(sig))
        }

        def slotsInVTable(vtable: CHIRVTable, cparams: Seq[SignatureType]): Iterator[(CHIRVTable.Entry, SignatureType, Int)] = {
          vtable.extDefs.iterator.flatMap { extDef =>
            val extType = extDef.extType.instantiate(cparams, Seq.empty)
            val extcparams = genericParams(extType)
            val vnum = extDef.funcTable.indexWhere { method =>
              (method.name == name || altName.contains(method.name)) &&
                method.originalSig.instantiate(extcparams, Seq.empty) == sig
            }
            Option.when(vnum >= 0)(extDef.funcTable(vnum), extType, vnum)
          }
        }

        def findVTableSlots(receiverType: SignatureType): Iterator[(CHIRVTable.Entry, SignatureType, Int)] = {
          val ownSlots = asClassTypeOpt(receiverType).iterator flatMap { rcvType =>
            slotsInVTable(rcvType.getCHIRVTable, genericParams(receiverType))
          }

          // Extensions may declare additional slots for the receiver itself or for any of its
          // super types (superclasses and interfaces, including interfaces added by extensions);
          // collectSuperTypes is the closure and contains the receiver itself
          val extensionSlots = resolver.collectSuperTypes(receiverType).iterator
            .flatMap { t =>
              resolver.extensionsOf(t).iterator.flatMap { ext =>
                resolver.typeSig(ext.tpe).matchInstantiated(t).toSeq.flatMap { case (cparams, _) =>
                  val extClass = asClassType(resolver.symType(ext).get)
                  slotsInVTable(extClass.getCHIRVTable, cparams)
                }
              }
            }

          ownSlots ++ extensionSlots
        }

        val slots = vtableTypes.iterator.flatMap(findVTableSlots).toSeq
        val (entry, refType, vnum) = slots.headOption.getOrElse {
          shouldNotReachHere(s"could not find VTable slot for $name${sig.toJETSignature} in $vtableTypes")
        }

        // TODO: unify logic with calcMethodRef?
        val refClass = asClassType(refType)
        // The chir vtable entry of an overflow operator is spelled with the
        // overflow-strategy prefix (`~`, `&`, `%`), while `entry.impl` is
        // whichever alias method happened to be bound to the canonical
        // operator func last (always the %-spelled one). Resolve the target
        // by the entry's own spelling, so that e.g. a throwing call site
        // dispatches through the `~+` slot whose implementation raises
        // OverflowException (mirrors cjc UpdateOperatorVTable behavior).
        val method = if (altName.nonEmpty) {
          Option(refClass.findDeclaredMethodOrNull(xstr(entry.name), gsig))
            .orElse(entry.impl)
            .getOrElse(refClass.findDeclaredMethodOrNull(xstr(name), gsig))
        } else {
          entry.impl.getOrElse(refClass.findDeclaredMethodOrNull(xstr(name), gsig))
        }

        val mak = if (isStatic) {
          MAK.STATIC_VIRTUAL
        } else {
          MAK.VIRTUAL
        }
        val _target = new MethodReference(method, mak, CompiledType(refType), vnum)
        val target = if (lparams.nonEmpty) {
          _target.toInstantiatedMethodReference(lparams, refType)
        } else {
          _target
        }

        val args = sourceArgVals.map(state.apply)
        val call = callMethod(target, Some(refType), Some(thisType), retType, isigParams, args, thisTypeInfo)
        state(e) = call

      case e: CHIR.InstanceOf =>
        val tpe = resolver.typeSig(e.testType)
        val obj = state(e.obj)
        val (refTpe, refObj) = if (tpe.isTraceableReference) {
          (tpe, obj)
        } else {
          val ValueSig(objTpe) = e.obj
          val ref = objTpe match {
            case objTpe: SignatureType.OptionLikeEnum =>
              if (objTpe.someType.isTypeVariable) {
                obj
              } else {
                createBox(objTpe, obj)
              }
            case objTpe =>
              if (objTpe.isTypeVariable || objTpe.isTraceableReference) {
                obj
              } else {
                createBox(objTpe, obj)
              }
          }
          (SignatureType.Box(tpe), ref)
        }
        state(e) = if (tpe.containsTypeVariables) {
          InstanceOfGeneric(refTpe)(refObj, loadTypeInfo(tpe))
        } else {
          InstanceOf(refTpe)(refObj)
        }

      case e: (CHIR.NumericCast | CHIR.StaticCast) =>
        import BitFieldExtract.*
        import SignatureType.*
        import AsmType.*

        val ValueSig(from) = e.value
        val value = state(e.value)
        val to = resolver.typeSig(e.targetTpe)

        val fromAsm = from.toAsm
        val toAsm = to.toAsm

        def fromTpe = ValueType.fromSig(from)

        def toTpe = ValueType.fromSig(to)

        val saturatingCast = e match {
          case e: CHIR.NumericCast => e.overflowStrategy match {
            case CHIR.OverflowStrategy.Checked => shouldNotReachHere("checked type cast")
            case CHIR.OverflowStrategy.Saturating => true
            case _ => false
          }
          case _ => false
        }
        if (saturatingCast) {
          (from, to) match {
            case (_: Integral, _: Integral) => // clamped below where needed
            case _ => notImplemented("saturating type cast")
          }
        }

        val throwingCast = e match {
          case e: CHIR.NumericCast => e.overflowStrategy match {
            case CHIR.OverflowStrategy.Throwing => true
            case _ => false
          }
          case _ => false
        }

        val shouldGenerateCheckedCast: Boolean = (from, to) match {
          case (from: Integral, to: Integral) =>
            // Throwing integral casts should be checked in two scenarios:
            // 1. You cast from unsigned type to signed and size of the type you are casting to
            // is smaller/equal(since u8 will always be fine in i16, u16 in i32, etc.).
            // 2. You cast from signed type to unsigned.
            // 3. You cast from wider type to narrower type.
            val isSameSignedness = fromAsm.signed != toAsm.signed
            val sizeCriteria = fromAsm.width > toAsm.width
            val unsignedToWiderSignedCast = fromAsm.isUnsigned && toAsm.width > fromAsm.width
            throwingCast && !unsignedToWiderSignedCast && (isSameSignedness || sizeCriteria)

          case (from: FloatingPoint, to: Integral) => throwingCast
          case _ => false
        }

        // Select the bound when the comparison holds, using an all-ones mask.
        // Branchless clamp via condition masks:
        //   c = (v > bound); mask = -c (all ones if over); v' = (v & ~mask) | (bound & mask)
        def clampSide(v: Node, tpe: ValueType, bound: Long, cond: Condition): Node = {
          val boundC = IntegralConst(tpe)(bound)
          val c = CondVal(Cmp(tpe, cond)(v, boundC))
          val cW = BFX(tpe, 0, 32, signExtension = false, c)
          val mask = Sub(IntegralConst(tpe)(0), cW)
          val notMask = Xor(mask, IntegralConst(tpe)(-1))
          Or(And(notMask, v), And(mask, boundC))
        }

        val n = (from, to) match {
          case _ if from == to =>
            value

          case (from: (Reference | InstantiatedReference | TypeVariable), to: (Reference | InstantiatedReference)) =>
            // TODO: remove this case when numeric cast will handle only *numeric* types
            CheckCast(to, trusted = true)(value)
            value

          case (from: (Record | InstantiatedRecord), to: (Record | InstantiatedRecord)) =>
            // TODO: check something
            ReinterpretCast(fromTpe, toTpe)(value)

          case (from: (Record | InstantiatedRecord), to: Tuple) =>
            // TODO: assert from is enum!
            ReinterpretCast(fromTpe, toTpe)(value)

          case (from: TypeVariable, to: TypeVariable) =>
            value

          case (from: Integral, to: Integral) =>
            if (shouldGenerateCheckedCast) {
              CheckedValueConvert(fromAsm, toAsm)(value)
            } else {
              // Saturating casts must clamp to the target range *before* truncation.
              // No clamping is needed when the target range fully contains the
              // source range (widening casts and same-width same-signedness casts).
              // Clamp analysis by source/target signedness:
              //   signed -> signed,   narrowing: clamp to [to.min, to.max] (both bounds representable in src)
              //   signed -> unsigned, narrowing: clamp negatives to 0; hi = 2^to.bits - 1 is either
              //                                  not representable in src (same width) or unreachable
              //   signed -> unsigned, widening:  hi unreachable; clamp negatives to 0
              //   unsigned -> signed, same width: clamp hi to to.max (representable); lo unreachable
              //   unsigned -> signed, narrowing: clamp hi to to.max; lo unreachable
              //   unsigned -> unsigned, any:     clamp hi to to.max when narrowing; lo unreachable
              val lowerNeeded = from.signed && (to.bits < from.bits || !to.signed)
              val upperNeeded = (to.bits < from.bits) || (to.bits == from.bits && !from.signed && to.signed)
              val needsClamp = saturatingCast && (lowerNeeded || upperNeeded)
              val clamped =
                if (!needsClamp) value
                else {
                  // min/max bounds of `to`; the comparisons follow the *source* signedness
                  val lo = if (to.signed) -(1L << (to.bits - 1)) else 0L
                  val hi = if (to.signed) (1L << (to.bits - 1)) - 1 else (if (to.bits == 64) -1L else (1L << to.bits) - 1)
                  val (loCond, hiCond) = if (from.signed) (Condition.LT, Condition.GT) else (Condition.ULT, Condition.UGT)

                  var v = value
                  if (upperNeeded) {
                    v = clampSide(v, fromTpe, hi, hiCond)
                  }
                  if (lowerNeeded) {
                    v = clampSide(v, fromTpe, lo, loCond)
                  }
                  v
                }
              BFX(toTpe, 0, (from.bits min to.bits), signExtension = from.signed, clamped)
            }

          case (from: Integral, UnicodeChar32) =>
            BFX(toTpe, 0, (from.bits min 32), signExtension = from.signed, value)

          case (UnicodeChar32, to: Integral) =>
            BFX(toTpe, 0, (32 min to.bits), signExtension = true, value)

          case (from: Integral, to: FloatingPoint) =>
            val fpToAsm = if (toAsm == F16) F32 else toAsm
            val res = fromAsm match {
              case U32 =>
                // Non-long values could be zero-extended to bigger signed type and then converted to float.
                val i64 = BFX(LongType, 0, from.bits, signExtension = false, value)
                ValueConvert(I64, fpToAsm)(i64)
              case _ =>
                val (adjFromAsm, adjValue) = if (fromAsm.isShortIntegral) {
                  (I32, BFX(IntType, 0, fromAsm.sizeInBits, signExtension = fromAsm.signed, value))
                } else {
                  (fromAsm, value)
                }
                ValueConvert(adjFromAsm, fpToAsm)(adjValue)
            }

            if (toAsm == F16) ValueConvert(F32, F16)(res) else res

          case (from: FloatingPoint, to: Integral) =>
            val (fpFromAsm, fpValue) = if (fromAsm == F16) {
              (F32, ValueConvert(F16, F32)(value))
            } else {
              (fromAsm, value)
            }

            if (shouldGenerateCheckedCast) {
              CheckedValueConvert(fpFromAsm, toAsm)(fpValue)
            } else {
              toAsm match {
                case I8 | U8 | I16 | U16 =>
                  // Floating-point casts saturate even with OverflowWrapping.
                  // Use the existing signed conversion (NaN -> 0), then clamp
                  // before narrowing so constant folding agrees with runtime.
                  val lo = if (to.signed) -(1L << (to.bits - 1)) else 0L
                  val hi = if (to.signed) (1L << (to.bits - 1)) - 1 else (1L << to.bits) - 1
                  var v = ValueConvert(fpFromAsm, I32)(fpValue)
                  v = clampSide(v, IntType, lo, Condition.LT)
                  v = clampSide(v, IntType, hi, Condition.GT)
                  BFX(toTpe, 0, to.bits, signExtension = to.signed, v)
                case _ => ValueConvert(fpFromAsm, toAsm)(fpValue)
              }
            }

          case (from: FloatingPoint, to: FloatingPoint) =>
            ValueConvert(fromAsm, toAsm)(value)

          case (Int32 | UInt32 | _: PrimitiveBasedEnum, Int32 | UInt32 | _: PrimitiveBasedEnum) =>
            value

          case (from @ OptionLikeEnum(_, _, x), to @ Tuple(Seq(Boolean, y))) =>
            // Have to account for erasure in case of recursive option types
            assert(x == y || (x == ReferenceType.cangjieStdCoreObject.sigType && y.isTraceableReference), s"cast from $from to $to")
            if (from.isNullableOption || x.isVariableSizeType) {
              // A value of an enum type involving type variables may arrive boxed
              // (std.core.Box) per the generic calling convention; then the cast must be
              // typed over the Box so ValueType.fromSig matches the traceable-ref arg.
              val enumType = if (!from.isTraceableReference && value.tpe.isTraceableRefType) SignatureType.Box(from) else from
              EnumCast(enumType)(value)
            } else {
              ReinterpretCast(fromTpe, toTpe)(value)
            }

          case (from: ClassBasedEnum, to: Tuple) =>
            val ctors = from.info.constructors
            val targetCtor = to.params.tail // first element is tag
            val indices = for {
              (c, idx) <- ctors.zipWithIndex
              iparams = c.params.map(_.instantiate(from.params, Seq.empty))
              if iparams.size == targetCtor.size
              if iparams zip targetCtor forall {
                case (x, y) if resolver.subType(x, y) => true
                // Ignore boxes that might have been inserted for recursive enums
                case (SignatureType.Box(x), y) if resolver.subType(x, y) => true
                case _ => false
              }
            } yield idx

            // Unfortunately there is no reliable way to distinguish differently named constructors
            // with same parameters when we get this "StaticClassCast" from Enum to Tuple.
            // So we have to pick arbitrary constructor representative which has "the same" layout
            // as expected Tuple and hope it works.
            // CJC leaves us no choice here.
            assert(indices.nonEmpty, s"$targetCtor -> ${ctors}")
            val idx = indices.head

            val enumName = resolver.classBasedEnumConstructorName(from.name, idx)
            val enumType = if (from.params.isEmpty) {
              CangjieReference(enumName)
            } else {
              InstantiatedReference(enumName, from.params)
            }
            EnumCast(enumType)(value)

          case (from: UnionBasedEnum, to: Tuple) =>
            // Plain tuples are laid out naturally aligned, while native (CJNative) union enums
            // are packed (tag u32 at +0, payload at +4), so the layouts diverge at the
            // bytecode-to-native boundary (see bug #161).
            // EnumCast is a reinterpret cast carrying the target repr as PackedTuple,
            // so ConstIndex references resolve against the packed layout matching the
            // native ABI; its arg/result types are governed by ValueType.fromSig(enumType).
            EnumCast(SignatureType.PackedTuple(to.params))(value)

          case (from: ZeroSizedEnum, to: Tuple) =>
            LConst(0)

          case (from: ZeroSizedEnum, UInt32) =>
            IConst(0)

          case (UInt32 | _: Tuple, to: ZeroSizedEnum) =>
            self.Void()

          case (_: CPointer, _: VArray) =>
            ReinterpretCast(fromTpe, toTpe)(value)

          case (from: Tuple, to: Tuple) =>
            assert(from.params.size == to.params.size, s"$from -> $to")
            ReinterpretCast(fromTpe, toTpe)(value)

          case _ => notImplemented(s"cast from ${from.toJETSignature} to ${to.toJETSignature}")
        }

        state(e) = n

      case e: CHIR.Branch =>
        val selectorVar = e.condition
        val ValueSig(sig) = selectorVar
        val selectorValue = state(selectorVar)

        val selector = BitFieldExtract.BFX(IntType, 0, sig.toAsm.sizeInBits, signExtension = false, selectorValue)
        val cond = Cmp(selector.tpe, Condition.NE)(selector, IConst(0))
        val branch = block.blockEnd.asInstanceOf[If]
        val proxy = branch.selector
        assert(proxy.isInstanceOf[Proxy] && proxy.singleUse == branch)
        proxy.replaceBy(cond)

      case e: CHIR.MultiBranch =>
        val branch = block.blockEnd.asInstanceOf[Switch]
        val proxy = branch.selector
        assert(proxy.isInstanceOf[Proxy] && proxy.singleUse == branch)
        proxy.replaceBy(BitFieldExtract.Truncate(state(e.condition)))

      case e: CHIR.Intrinsic =>
        import CHIR.Intrinsic.Kind as IK
        e.kind match {
          case CHIR.Intrinsic.Kind.Preinitialize =>
            assert(pkg.packageInitFunc == func, method)
            for (v <- pkg.values) v match {
              case g: CHIR.GlobalVar if !resolver.isImported(g) =>
                val declType = g.declaringDef.flatMap(resolver.symType).getOrElse(resolver.findClass(g.packageName).get)
                val field = asClassType(declType).findDeclaredFieldOrNull(xstr(resolver.symName(g)))
                assert(field.isStatic, field)
                val value = g.initializer.map {
                  case _: CHIR.UnitLiteralValue => null
                  case _: CHIR.NullLiteral => IntegralConst(ValueType.fromSig(field.getType))(0)
                  case v: CHIR.IntLiteral => IntegralConst(ValueType.fromSig(field.getType))(v.value)
                  case v: CHIR.FloatLiteral => field.getType match {
                    case SignatureType.Float32 => FConst(v.value.toFloat)
                    case SignatureType.Float64 => DConst(v.value)
                    case t => notImplemented(s"unexpected static field type ${t.toJETSignature} of field $field")
                  }
                  case v: CHIR.BoolLiteral => IConst(if (v.value) 1 else 0)
                  case v: CHIR.RuneLiteral => IConst(v.value.toInt)
                  case v: CHIR.StringLiteral => constString(v.value)
                  case v: CHIR.Func =>
                    // Such initializers must be called explicitly in CHIR from corresponding global init.
                    null
                }.orNull
                value match {
                  case null =>
                    // nothing to do
                  case StackAlloc.Local(allocType) =>
                    // string
                    val mem = GetStaticFieldSeqRef(DerivedPtr.Global(), staticFieldRef(g))
                    copy(allocType, mem, value)
                  case _ =>
                    StoreStaticFieldSeq(DerivedPtr.Global(), value, staticFieldRef(g))
                }
              case _ =>
            }

          case CHIR.Intrinsic.Kind.BeginCatch =>
            e.args match {
              case Seq(ex: CHIR.LocalVar) =>
                state(e) = state(ex)
            }

          case CHIR.Intrinsic.Kind.ArrayGetUnchecked |
               CHIR.Intrinsic.Kind.ArrayGetRefUnchecked |
               CHIR.Intrinsic.Kind.ArrayGet =>
            // TODO: ArrayIndexCheck
            val args = e.args
            val ValueSig(arrayType) = args.head
            val (array, idx) = args match {
              case Seq(array, idx) => (state(array), state(idx))
            }
            state(e) = arrayGet(arrayType, array, idx)

          case CHIR.Intrinsic.Kind.ArraySetUnchecked |
               CHIR.Intrinsic.Kind.ArraySet =>
            // TODO: ArrayIndexCheck
            val args = e.args
            val ValueSig(arrayType) = args.head
            val (obj, idx, value) = args match {
              case Seq(obj, idx, value) => (state(obj), state(idx), state(value))
            }
            arrayPut(arrayType, obj, idx, value)

          case CHIR.Intrinsic.Kind.VArraySet =>
            // TODO: ArrayIndexCheck
            val Seq(array, value, index) = e.args
            val ValueSig(arrayType: SignatureType.VArray) = array
            val base = array match {
              case global: CHIR.GlobalVar =>
                val field = staticFieldRef(global)
                packageInitCheck(asClassType(field.refType))
                GetStaticFieldSeqRef(DerivedPtr.Global(), field)
              case _ => state(array)
            }
            varrayPut(arrayType, base, state(index), state(value))

          case CHIR.Intrinsic.Kind.VArrayGet =>
            // TODO: ArrayIndexCheck
            val array +: indices = e.args
            var ValueSig(arrayType: SignatureType.VArray) = array
            var value = array match {
              case global: CHIR.GlobalVar =>
                val field = staticFieldRef(global)
                packageInitCheck(asClassType(field.refType))
                GetStaticFieldSeqRef(DerivedPtr.Global(), field)
              case _ => state(array)
            }
            for ((index, i) <- indices.zipWithIndex) {
              value = varrayGet(arrayType, value, state(index))
              if (i + 1 < indices.size) {
                arrayType = arrayType.elemType.asInstanceOf[SignatureType.VArray]
              }
            }
            state(e) = value

          case CHIR.Intrinsic.Kind.ArraySize =>
            val obj = state(e.args.head)
            state(e) = CangjieArrayLength(obj)

          case CHIR.Intrinsic.Kind.ArrayBuiltinCopyTo =>
            val args = e.args
            val ValueSig(arrayType) = args.head
            val (src, dst, srcStart, dstStart, len) = args match {
              case Seq(src, dst, srcStart, dstStart, len) => (state(src), state(dst), state(srcStart), state(dstStart), state(len))
            }
            ArrayBuiltInCopyTo(arrayType)(src, dst, srcStart, dstStart, len)

          case CHIR.Intrinsic.Kind.AtomicLoad =>
            val args = e.args
            val ValueSig(refType) = args.head
            val obj = args match {
              case Seq(obj, _) => state(obj)
            }
            val Seq(field) = declaredFields(refType)
            state(e) = eraseAtomicResult(field, AtomicOps.Load(obj.tpe, field)(obj))

          case CHIR.Intrinsic.Kind.AtomicStore =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, value) = args match {
              case Seq(obj, value, _) => (state(obj), state(value))
            }
            val Seq(field) = declaredFields(refType)
            AtomicOps.Store(obj.tpe, field)(obj, PutMemoryOperation.adjustValue(field.fieldType.toAsm, eraseAtomicValue(field, value)))

          case CHIR.Intrinsic.Kind.AtomicCAS =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, compareVal, swapVal) = args match {
              case Seq(obj, compareVal, swapVal, _, _) => (state(obj), state(compareVal), state(swapVal))
            }
            val Seq(field) = declaredFields(refType)
            state(e) = AtomicOps.CAS(obj.tpe, field)(obj, compareVal, swapVal)

          case CHIR.Intrinsic.Kind.AtomicSwap =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, value) = args match {
              case Seq(obj, value, _) => (state(obj), state(value))
            }
            val Seq(field) = declaredFields(refType)
            state(e) = eraseAtomicResult(field, AtomicOps.Simple.swap(obj.tpe, field)(obj, eraseAtomicValue(field, value)))

          case CHIR.Intrinsic.Kind.AtomicFetchAdd =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, value) = args match {
              case Seq(obj, value, _) => (state(obj), state(value))
            }
            val Seq(field) = declaredFields(refType)
            state(e) = AtomicOps.Simple.fetchAdd(obj.tpe, field)(obj, value)

          case CHIR.Intrinsic.Kind.AtomicFetchSub =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, value) = args match {
              case Seq(obj, value, _) => (state(obj), state(value))
            }
            val Seq(field) = declaredFields(refType)
            state(e) = AtomicOps.Simple.fetchSub(obj.tpe, field)(obj, value)

          case CHIR.Intrinsic.Kind.AtomicFetchAnd =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, value) = args match {
              case Seq(obj, value, _) => (state(obj), state(value))
            }
            val Seq(field) = declaredFields(refType)
            state(e) = AtomicOps.Simple.fetchAnd(obj.tpe, field)(obj, value)

          case CHIR.Intrinsic.Kind.AtomicFetchOr =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, value) = args match {
              case Seq(obj, value, _) => (state(obj), state(value))
            }
            val Seq(field) = declaredFields(refType)
            state(e) = AtomicOps.Simple.fetchOr(obj.tpe, field)(obj, value)

          case CHIR.Intrinsic.Kind.AtomicFetchXor =>
            val args = e.args
            val ValueSig(refType) = args.head
            val (obj, value) = args match {
              case Seq(obj, value, _) => (state(obj), state(value))
            }
            val Seq(field) = declaredFields(refType)
            state(e) = AtomicOps.Simple.fetchXor(obj.tpe, field)(obj, value)

          case CHIR.Intrinsic.Kind.Sqrt =>
            e.args.map(state.apply) match {
              case Seq(x) =>
                val kind = if (x.tpe == DoubleType) Java.Lang.MathIntrinsic.D_SQRT else Java.Lang.MathIntrinsic.F_SQRT
                state(e) = unaryMathIntrinsic(kind, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Pow =>
            e.args.map(state.apply) match {
              case Seq(x, y) =>
                val kind = if (x.tpe == DoubleType) Java.Lang.MathIntrinsic.D_POW else Java.Lang.MathIntrinsic.F_POW
                state(e) = mathIntrinsic(kind, Seq(x, y), e.args.head)
            }

          case CHIR.Intrinsic.Kind.Sin =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_SIN, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Cos =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_COS, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Log =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_LOG, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Ceil =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_CEIL, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Floor =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_FLOOR, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Log10 =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_LOG10, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Log2 =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_LOG2, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Exp =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_EXP, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Exp2 =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_EXP2, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.Trunc =>
            e.args.map(state.apply) match {
              case Seq(x) => state(e) = unaryMathIntrinsic(Java.Lang.MathIntrinsic.D_TRUNC, x, e.args.head)
            }

          case CHIR.Intrinsic.Kind.PowI =>
            e.args.map(state.apply) match {
              case Seq(x, n) =>
                val ValueSig(baseSignature) = e.args.head
                val baseAsm = baseSignature.toAsm
                val base = if (baseAsm == AsmType.F16) ValueConvert(AsmType.F16, AsmType.F32)(x) else x
                val exponent = if (n.tpe == IntType) BitFieldExtract.SignExtend(n) else n
                val result = PowI(base, exponent)
                state(e) = if (baseAsm == AsmType.F16) ValueConvert(AsmType.F32, AsmType.F16)(result) else result
            }

          case CHIR.Intrinsic.Kind.Abs | CHIR.Intrinsic.Kind.Fabs =>
            e.args.map(state.apply) match {
              case Seq(x) =>
                state(e) = Abs(x)
            }

          case CHIR.Intrinsic.Kind.CPointerRead =>
            val args = e.args
            val ValueSig(cpointerType: SignatureType.CPointer) = args.head
            val (base, idx) = args match {
              case Seq(base, idx) => (state(base), state(idx))
            }
            cpointerType.pointee match {
              case pointee: SignatureType =>
                state(e) = if (pointee.isZST) {
                  // CPointer<Unit> means void*
                  Void()
                } else {
                  val mem = Add(base, Mul(typeSize(pointee), idx))
                  if (pointee.isPrimitive) {
                    LoadMemory(pointee.toAsm, pointee, atomic = false)(mem)
                  } else if (pointee.isVariableSizeType) {
                    val field = createNoneReferenceNode(cpointerType, pointee)
                    LoadFieldSeq(DerivedPtr.Local(), mem, field, loadTypeInfo(pointee))
                  } else {
                    assert(pointee.isRecord)
                    val local = StackAlloc.Local(pointee)
                    copy(pointee, local, mem)
                    local
                  }
                }
              case _ =>
                // TODO pointer to a method?
                shouldNotReachHere(cpointerType)
            }

          case CHIR.Intrinsic.Kind.CPointerWrite =>
            val args = e.args
            val ValueSig(cpointerType: SignatureType.CPointer) = args.head
            val (base, idx, value) = args match {
              case Seq(base, idx, value) => (state(base), state(idx), state(value))
            }
            cpointerType.pointee match {
              case pointee: SignatureType =>
                if (pointee.isZST) {
                  // CPointer<Unit> means void*
                  // so do nothing
                } else {
                  val mem = Add(base, Mul(typeSize(pointee), idx))
                  if (pointee.isPrimitive) {
                    StoreMemory(pointee.toAsm, pointee, atomic = false)(mem, value)
                  } else if (pointee.isVariableSizeType) {
                    val field = createNoneReferenceNode(cpointerType, pointee)
                    StoreFieldSeq(DerivedPtr.Local(), mem, value, field, loadTypeInfo(pointee))
                  } else {
                    assert(pointee.isRecord)
                    copy(pointee, mem, value)
                  }
                }
              case _ =>
                // TODO pointer to a method?
                shouldNotReachHere(cpointerType)
            }


          case CHIR.Intrinsic.Kind.CPointerInit0 =>
            state(e) = LConst(0)

          case CHIR.Intrinsic.Kind.CPointerInit1 =>
            state(e) = state(e.args.head)

          case CHIR.Intrinsic.Kind.ExclusiveScope =>
            val Seq(executor, closure) = e.args
            val ValueSig(executorType) = executor
            val ValueSig(closureType) = closure
            // the wrapper stores the user function's result in a captured field
            // so the intrinsic itself returns Unit
            assert(resolver.typeSig(e.resultTpe) == SignatureType.Unit)
            CJIntrinsic.exclusiveScope(executorType, closureType)(state(executor), state(closure))
            state(e) = Void()

          case CHIR.Intrinsic.Kind.CStringInit =>
            state(e) = state(e.args.head)

          case CHIR.Intrinsic.Kind.FillInStackTrace =>
            // The first argument is a dummy pc array; the runtime allocates a fresh result array.
            val Seq(_, msgArray) = e.args.map(state.apply)
            val resultType = resolver.typeSig(e.resultTpe).asInstanceOf[SignatureType.CangjieArray]
            state(e) = CJIntrinsic.fillInStackTrace(resultType)(loadTypeInfo(resultType), msgArray)

          case CHIR.Intrinsic.Kind.DecodeStackTrace =>
            val Seq(ip, pc, funcDesc) = e.args.map(state.apply)
            val recordType = resolver.typeSig(e.resultTpe)
            val sret = StackAlloc.Local(recordType, workaroundForNonZeroedTraceableRecords = true)
            CJIntrinsic.decodeStackTrace(recordType)(
              sret, ip, pc, funcDesc,
              loadTypeInfo(SignatureType.CangjieArray(SignatureType.UInt8)))
            state(e) = sret

          case CHIR.Intrinsic.Kind.FuncRefeq =>
            notImplemented("function reference identity comparison")

          case CHIR.Intrinsic.Kind.CPointerAdd =>
            val args = e.args
            val ValueSig(cpointerType: SignatureType.CPointer) = args.head
            val (base, offset) = args match {
              case Seq(base, offset) => (state(base), state(offset))
            }
            cpointerType.pointee match {
              case pointee: SignatureType if pointee.isZST =>
                // Zero-sized pointees do not advance the address.
                state(e) = base
              case pointee: SignatureType =>
                state(e) = Add(base, Mul(offset, typeSize(pointee)))
              case _ =>
                shouldNotReachHere(cpointerType)
            }

          case CHIR.Intrinsic.Kind.CPointerGetPointerAddress =>
            // CPointer is a raw address word; UIntNative is the same register kind (U64)
            state(e) = state(e.args.head)

          case CHIR.Intrinsic.Kind.CStringConvertCstrToPtr =>
            // CString (BString) and CPointer<UInt8> are the same raw address word;
            // exact inverse of CStringInit (also an identity)
            state(e) = state(e.args.head)

          case CHIR.Intrinsic.Kind.FutureInit =>
            val Seq(future) = e.args
            val ValueSig(futureType) = future
            state(e) = CJIntrinsic.futureInit(futureType)(state(future))

          case CHIR.Intrinsic.Kind.FutureIsComplete =>
            val Seq(future) = e.args
            val ValueSig(futureType) = future
            state(e) = CJIntrinsic.futureIsComplete(futureType)(state(future))

          case CHIR.Intrinsic.Kind.FutureWait =>
            val Seq(future, timeout) = e.args
            val ValueSig(futureType) = future
            state(e) = CJIntrinsic.futureWait(futureType)(state(future), state(timeout))

          case CHIR.Intrinsic.Kind.FutureNotifyAll =>
            val Seq(future) = e.args
            val ValueSig(futureType) = future
            state(e) = CJIntrinsic.futureNotifyAll(futureType)(state(future))

          case CHIR.Intrinsic.Kind.Sleep =>
            val Seq(timeout) = e.args
            state(e) = CJIntrinsic.sleep(state(timeout))

          case CHIR.Intrinsic.Kind.SetThreadObject =>
            val Seq(thread) = e.args
            val ValueSig(threadType) = thread
            state(e) = CJIntrinsic.setThreadObject(threadType)(state(thread))

          case CHIR.Intrinsic.Kind.IsThreadObjectInited =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.isThreadObjectInited()

          case CHIR.Intrinsic.Kind.GetThreadObject =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getThreadObject(resolver.typeSig(e.resultTpe))()

          case CHIR.Intrinsic.Kind.DumpAllThreadsInfo =>
            require(e.args.isEmpty)
            // Runtime allocates the result RawArray<ThreadSnapshotInfo> itself
            val resultType = resolver.typeSig(e.resultTpe).asInstanceOf[SignatureType.CangjieArray]
            val stackTraceType = SignatureType.CangjieArray(ReferenceType.cangjieStdCoreStackTraceDataSig)
            // TypeInfo of the ArrayRef<UInt8> to store strings (thread/class/method/file name)
            val charArrayType = SignatureType.CangjieArray(SignatureType.UInt8)
            state(e) = CJIntrinsic.dumpAllThreadsInfo(resultType)(
              loadTypeInfo(resultType), loadTypeInfo(stackTraceType), loadTypeInfo(charArrayType))

          case CHIR.Intrinsic.Kind.DumpCurrentThreadInfo =>
            require(e.args.isEmpty)
            val recordType = resolver.typeSig(e.resultTpe)
            val stackTraceType = SignatureType.CangjieArray(ReferenceType.cangjieStdCoreStackTraceDataSig)
            // TypeInfo of the ArrayRef<UInt8> to store strings (thread/class/method/file name)
            val charArrayType = SignatureType.CangjieArray(SignatureType.UInt8)
            val sret = StackAlloc.Local(recordType, workaroundForNonZeroedTraceableRecords = true)
            CJIntrinsic.dumpCurrentThreadInfo(recordType)(
              sret, loadTypeInfo(stackTraceType), loadTypeInfo(charArrayType))
            state(e) = sret

          case CHIR.Intrinsic.Kind.GetThreadNumber =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getThreadNumber()

          case CHIR.Intrinsic.Kind.GetBlockingThreadNumber =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getBlockingThreadNumber()

          case CHIR.Intrinsic.Kind.GetNativeThreadNumber =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getNativeThreadNumber()

          case CHIR.Intrinsic.Kind.GetMaxHeapSize =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getMaxHeapSize()

          case CHIR.Intrinsic.Kind.GetAllocateHeapSize =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getAllocateHeapSize()

          case CHIR.Intrinsic.Kind.GetRealHeapSize =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getRealHeapSize()

          case CHIR.Intrinsic.Kind.GetGCCount =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getGCCount()

          case CHIR.Intrinsic.Kind.GetGCTimeUs =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getGCTimeUs()

          case CHIR.Intrinsic.Kind.GetGCFreedSize =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.getGCFreedSize()

          case CHIR.Intrinsic.Kind.SetGCThreshold =>
            val Seq(threshold) = e.args
            state(e) = CJIntrinsic.setGCThreshold(state(threshold))

          case CHIR.Intrinsic.Kind.InvokeGC =>
            val Seq(heavy) = e.args
            state(e) = CJIntrinsic.invokeGC(state(heavy))

          case CHIR.Intrinsic.Kind.DumpCjHeapData =>
            val Seq(fd) = e.args
            state(e) = CJIntrinsic.dumpCjHeapData(state(fd))

          case CHIR.Intrinsic.Kind.StartCjCPUProfiling =>
            require(e.args.isEmpty)
            state(e) = CJIntrinsic.startCjCPUProfiling()

          case CHIR.Intrinsic.Kind.StopCjCPUProfiling =>
            val Seq(fd) = e.args
            state(e) = CJIntrinsic.stopCjCPUProfiling(state(fd))

          case CHIR.Intrinsic.Kind.MutexInit =>
            val Seq(mutex) = e.args
            val ValueSig(mutexType) = mutex
            state(e) = CJIntrinsic.mutexInit(mutexType)(state(mutex))

          case CHIR.Intrinsic.Kind.CjMutexLock =>
            val Seq(mutex) = e.args
            val ValueSig(mutexType) = mutex
            state(e) = CJIntrinsic.mutexLock(mutexType)(state(mutex))

          case CHIR.Intrinsic.Kind.MutexTryLock =>
            val Seq(mutex) = e.args
            val ValueSig(mutexType) = mutex
            state(e) = CJIntrinsic.mutexTryLock(mutexType)(state(mutex))

          case CHIR.Intrinsic.Kind.MutexCheckStatus =>
            val Seq(mutex) = e.args
            val ValueSig(mutexType) = mutex
            state(e) = CJIntrinsic.mutexCheckStatus(mutexType)(state(mutex))

          case CHIR.Intrinsic.Kind.MutexUnlock =>
            val Seq(mutex) = e.args
            val ValueSig(mutexType) = mutex
            state(e) = CJIntrinsic.mutexUnlock(mutexType)(state(mutex))

          case CHIR.Intrinsic.Kind.MonitorInit =>
            val Seq(monitor) = e.args
            val ValueSig(monitorType) = monitor
            state(e) = CJIntrinsic.monitorInit(monitorType)(state(monitor))

          case CHIR.Intrinsic.Kind.WaitQueueInit =>
            val Seq(waitQueue) = e.args
            val ValueSig(waitQueueType) = waitQueue
            state(e) = CJIntrinsic.waitQueueInit(waitQueueType)(state(waitQueue))

          case CHIR.Intrinsic.Kind.MoitiorWait =>
            val Seq(monitor, timeout) = e.args
            val ValueSig(monitorType) = monitor
            state(e) = CJIntrinsic.monitorWait(monitorType)(state(monitor), state(timeout))

          case CHIR.Intrinsic.Kind.MoitiorNotify =>
            val Seq(monitor) = e.args
            val ValueSig(monitorType) = monitor
            state(e) = CJIntrinsic.monitorNotify(monitorType)(state(monitor))

          case CHIR.Intrinsic.Kind.MoitiorNotifyAll =>
            val Seq(monitor) = e.args
            val ValueSig(monitorType) = monitor
            state(e) = CJIntrinsic.monitorNotifyAll(monitorType)(state(monitor))

          case CHIR.Intrinsic.Kind.MultiConditionWait =>
            val Seq(monitor, waitQueue, timeout) = e.args
            val ValueSig(monitorType) = monitor
            val ValueSig(waitQueueType) = waitQueue
            state(e) = CJIntrinsic.multiConditionWait(monitorType, waitQueueType)(
              state(monitor), state(waitQueue), state(timeout))

          case CHIR.Intrinsic.Kind.MultiConditionNotify =>
            val Seq(monitor, waitQueue) = e.args
            val ValueSig(monitorType) = monitor
            val ValueSig(waitQueueType) = waitQueue
            state(e) = CJIntrinsic.multiConditionNotify(monitorType, waitQueueType)(
              state(monitor), state(waitQueue))

          case CHIR.Intrinsic.Kind.MultiConditionNotifyAll =>
            val Seq(monitor, waitQueue) = e.args
            val ValueSig(monitorType) = monitor
            val ValueSig(waitQueueType) = waitQueue
            state(e) = CJIntrinsic.multiConditionNotifyAll(monitorType, waitQueueType)(
              state(monitor), state(waitQueue))

          case CHIR.Intrinsic.Kind.InoutParam =>
            e.args.head match {
              case g: CHIR.GlobalVar =>
                state(e) = GetStaticFieldSeqRef(DerivedPtr.Global(), staticFieldRef(g))
              case arg: (CHIR.Parameter | CHIR.LocalVar) =>
                state(e) = InoutParam(arg)(state(arg))
            }

          case CHIR.Intrinsic.Kind.BlackBox =>
            state(e) = state(e.args.head)

          case CHIR.Intrinsic.Kind.ArrayAcquireRawData =>
            val args = e.args
            val array = state(args.head)
            val ValueSig(arrayType: SignatureType.CangjieArray) = args.head
            val isCopy = StackAlloc.Local(AddrUInt)
            state(e) = CJIntrinsic.acquireRawData(arrayType.elemType)(array, isCopy)

          case CHIR.Intrinsic.Kind.ArrayReleaseRawData =>
            val args = e.args
            val (array, cpointer) = args match {
              case Seq(array, cpointer) => (state(array), state(cpointer))
            }
            val ValueSig(arrayType: SignatureType.CangjieArray) = args.head
            state(e) = CJIntrinsic.releaseRawData(arrayType.elemType)(array, cpointer)

          case CHIR.Intrinsic.Kind.ObjectZeroValue =>
            val sig = resolver.typeSig(e.resultTpe)
            val res = if (sig.isZST) {
              Void()
            } else if (sig.isVariableSizeType) {
              ZeroValueGeneric(loadTypeInfo(sig))
            } else if (sig.isRecord) {
              StackAlloc.Local(sig, workaroundForNonZeroedTraceableRecords = true)
            } else {
              ZeroValueNode(ValueType.fromSig(sig))
            }
            state(e) = res

          case CHIR.Intrinsic.Kind.GetTypeForTypeParameter =>
            // Dereferences first field typeName from TypeInfo of given type parameter
            val sig = resolver.typeSig(e.resultTpe)
            assert(sig == SignatureType.BString, sig)
            val Seq(tv) = e.instantiatedTypeArgs
            val tvSig = resolver.typeSig(tv)
            val ti = loadTypeInfo(tvSig)
            state(e) = LoadMemory(sig.toAsm, sig, atomic = false)(ti)

          case IK.OverflowCheckedAdd | IK.OverflowCheckedSub | IK.OverflowCheckedMul |
               IK.OverflowCheckedDiv | IK.OverflowCheckedMod | IK.OverflowCheckedPow |
               IK.OverflowCheckedInc | IK.OverflowCheckedDec | IK.OverflowCheckedNeg =>
            state(e) = lowerCheckedOverflowIntrinsic(e.kind, e, e.args.map(state.apply))

          case IK.OverflowThrowingInc   | IK.OverflowThrowingDec   | IK.OverflowThrowingNeg   |
               IK.OverflowSaturatingInc | IK.OverflowSaturatingDec | IK.OverflowSaturatingNeg |
               IK.OverflowWrappingInc   | IK.OverflowWrappingDec   | IK.OverflowWrappingNeg   =>
            state(e) = lowerUnaryOverflowIntrinsic(method, e, e.kind, e.args.map(state.apply))

          case IK.OverflowThrowingAdd   | IK.OverflowThrowingSub   | IK.OverflowThrowingMul   |
               IK.OverflowThrowingDiv   | IK.OverflowThrowingMod   | IK.OverflowThrowingPow   |
               IK.OverflowSaturatingAdd | IK.OverflowSaturatingSub | IK.OverflowSaturatingMul |
               IK.OverflowSaturatingDiv | IK.OverflowSaturatingMod | IK.OverflowSaturatingPow |
               IK.OverflowWrappingAdd   | IK.OverflowWrappingSub   | IK.OverflowWrappingMul   |
               IK.OverflowWrappingDiv   | IK.OverflowWrappingMod   | IK.OverflowWrappingPow   =>
            state(e) = lowerBinaryOverflowIntrinsic(method, e, e.kind, e.args.map(state.apply))

          case IK.VectorCompare32 =>
            val Seq(array1, offset1, array2, offset2) = e.args.map(state.apply)
            state(e) = VectorCompare32(array1, offset1, array2, offset2)

          case IK.VectorIndexByte32 =>
            val Seq(array, offset, target) = e.args.map(state.apply)
            state(e) = VectorIndexByte32(array, offset, target)

          case IK.ObjectRefEq | IK.RawArrayRefEq =>
            val Seq(l, r) = e.args
            state(e) = CondVal(Cmp(TRefType, Condition.EQ)(state(l), state(r)))

          case IK.BitCast =>
            val Seq(arg) = e.args
            val value = state(arg)
            val ValueSig(fromSig) = arg
            val toSig = resolver.typeSig(e.resultTpe)
            assert(fromSig.toAsm.sizeInBits == toSig.toAsm.sizeInBits &&
              fromSig.isTraceableReference == toSig.isTraceableReference,
              s"unexpected bitcast from $fromSig to $toSig")
            state(e) = ReinterpretCast(value.tpe, ValueType.fromSig(toSig))(value)

          case IK.SizeOf | IK.AlignOf =>
            val Seq(t) = e.instantiatedTypeArgs
            val sig = resolver.typeSig(t)
            assert(ValueType.fromSig(resolver.typeSig(e.resultTpe)) == LongType, e.resultTpe)
            state(e) = if (e.kind == IK.SizeOf) typeSize(sig) else typeAlign(sig)
        }

      case e: CHIR.Spawn =>
        val objVar = e.obj
        val obj = state(objVar)
        val ValueSig(objSig) = objVar
        e.executeClosure match {
          case None =>
            val retType = resolver.typeSig(e.resultTpe)
            SpawnFuture(retType)(obj)
            state(e) = obj
          case Some(_) =>
            SpawnClosure(objSig)(obj)
        }

      case e: CHIR.Debug =>
        // TODO: support debug

      case e: CHIR.GetRTTIStatic =>
        resolver.typeSig(e.rttiType) match {
          case SignatureType.ThisTypeInfo =>
            assert(rootMethod.hasThisTypeInfoParameter)
            state(e) = rootMethodParam(rootMethod.getThisTypeInfoArgIdx)
          case t =>
            state(e) = loadTypeInfo(t)
        }

      case e: CHIR.Constant =>
        def intConst(v: Long, l: CHIR.Literal): Node = {
          l.tpe match {
            case CHIR.BuiltinType.Int8 | CHIR.BuiltinType.Int16 | CHIR.BuiltinType.Int32 |
                 CHIR.BuiltinType.UInt8 | CHIR.BuiltinType.UInt16 | CHIR.BuiltinType.UInt32 |
                 CHIR.BuiltinType.Boolean |
                 CHIR.BuiltinType.Rune => IConst(v.toInt)
            case CHIR.BuiltinType.Int64 | CHIR.BuiltinType.IntNative |
                 CHIR.BuiltinType.UInt64 | CHIR.BuiltinType.UIntNative => LConst(v)
            case CHIR.BuiltinType.Float16 => notImplemented(s"FLOAT16: $v")
            case CHIR.BuiltinType.Float32 => FConst(v.toFloat)
            case CHIR.BuiltinType.Float64 => DConst(v.toDouble)
            case CHIR.BuiltinType.Unit | CHIR.BuiltinType.Nothing => IntegralConst(AddrType)(v)
            case _: CHIR.CustomType | _: CHIR.VArrayType | _: CHIR.TupleType |
                 _: CHIR.CPointerType => IntegralConst(AddrType)(v)
            case CHIR.BuiltinType.CString => IntegralConst(AddrType)(v)
            case t: CHIR.GenericType =>
              // std.unittest assertion macros might produce this garbage
              assert(v == 0, t.identifier)
              val sig = resolver.typeSig(t)
              ZeroValueGeneric(loadTypeInfo(sig))
          }
        }
        val value = e.literal match {
          case v: CHIR.BoolLiteral => IConst(if (v.value) 1 else 0)
          case _: CHIR.UnitLiteralValue => Void()
          case v: CHIR.RuneLiteral => IConst(v.value.toInt)
          case v: CHIR.NullLiteral => if (resolver.typeSig(e.resultTpe).isTraceableReference) Null() else intConst(0, v)
          case v: CHIR.IntLiteral => intConst(v.value, v)
          case v: CHIR.FloatLiteral => v.tpe match {
            case CHIR.BuiltinType.Float16 => IConst(java.lang.Float.floatToRawIntBits(v.value.toFloat)) // TODO: proper Float16
            case CHIR.BuiltinType.Float32 => FConst(v.value.toFloat)
            case CHIR.BuiltinType.Float64 => DConst(v.value)
          }
          case v: CHIR.StringLiteral => constString(v.value)
        }
        state(e) = value

      case e: CHIR.Load =>
        e.location match {
          case loc: (CHIR.LocalVar | CHIR.Parameter) =>
            val ValueSig(sig) = loc
            val mem = state(loc)
            val n = if (sig.isZST) {
              // nothing to do
              Void()
            } else if (needsCopy(sig) && !sig.isVariableSizeType) {
              val res = StackAlloc.Local(sig)
              copy(sig, res, mem)
              res
            } else {
              mem match {
                case mem @ GetFieldSeqRef(fields, _, base) =>
                  assert(sig == mem.resType, s"$sig != ${mem.resType} in $mem")
                  LoadFieldSeq(maybeDerivedPtrBase(mem), base, fields*)
                case mem @ GetStaticFieldSeqRef(fields) =>
                  assert(sig == mem.resType, s"$sig != ${mem.resType} in $mem")
                  LoadStaticFieldSeq(DerivedPtr.Global(), fields*)
                case mem =>
                  if (sig.isRecord || sig.isTraceableReference || sig.isPrimitive || sig.isTypeVariable) {
                    mem
                  } else {
                    LoadMemory(sig.toAsm, sig, atomic = false)(mem)
                  }
              }
            }
            state(e) = n
          case loc: CHIR.GlobalVar =>
            val field = staticFieldRef(loc)
            val n = if (field.fieldType.isZST) {
              Void()
            } else if (needsCopy(field.fieldType)) {
              val local = StackAlloc.Local(field.fieldType)
              val addr = GetStaticFieldSeqRef(DerivedPtr.Global(), field)
              copy(field.fieldType, local, addr)
              local
            } else {
              LoadStaticFieldSeq(DerivedPtr.Global(), field)
            }
            state(e) = n
        }

      case e: CHIR.Store =>
        val valueVar = e.value
        val ValueSig(sig) = valueVar
        val value = state(valueVar)
        e.location match {
          case loc: (CHIR.LocalVar | CHIR.Parameter) =>
            if (sig.isZST) {
              // nothing to do

            } else {
              val mem = state(loc)
              writeBarrier()
              if (!sig.isVariableSizeType && needsCopy(sig)) {
                value match {
                  case ZeroValueNode() =>
                    val zeroRec = StackAlloc.Local(sig, workaroundForNonZeroedTraceableRecords = true)
                    copy(sig, mem, zeroRec)
                  case _ =>
                    copy(sig, mem, value)
                }
              } else {
                mem match {
                  case GetFieldSeqRef(fields, _, base) =>
                    StoreFieldSeq(maybeDerivedPtrBase(mem), base, value, fields*)
                  case GetStaticFieldSeqRef(fields) =>
                    StoreStaticFieldSeq(DerivedPtr.Global(), value, fields*)
                  case mem =>
                    if (sig.isTraceableReference || sig.isPrimitive || sig.isVariableSizeType) {
                      state(loc) = value
                    } else {
                      shouldNotReachHere(sig.toJETSignature)
                    }
                }
              }
            }
          case loc: CHIR.GlobalVar =>
            val staticField = staticFieldRef(loc)
            if (sig.isZST) {
              // nothing to do

            } else {
              val symRefType = asClassType(staticField.refType)

              ensurePrepared(symRefType)
              packageInitCheck(symRefType)

              val value = state(valueVar)
              if (needsCopy(staticField.fieldType)) {
                val addr = GetStaticFieldSeqRef(DerivedPtr.Global(), staticField)
                copy(sig, addr, value)
              } else {
                writeBarrier()
                StoreStaticFieldSeq(DerivedPtr.Global(), value, staticField)
              }
            }
        }

      case _: CHIR.Goto =>
        assert(block.blockEnd.isInstanceOf[Goto])

      case _: CHIR.Exit =>
        val retType = rootMethod.getReturnType
        val retVal = if (retType.isZST) {
          Void()
        } else {
          val r = func.retVal
          if (r.isEmpty) {
            Void()
          } else if (rootMethod.hasRetByValParameter) {
            val retByVal = rootMethodParam(rootMethod.getRetByValArgIdx)
            val abiRetValType = rootMethod.getMethodType.parameterType(rootMethod.getMethodType.getRetByValArgIdx)
            abiRetValType match {
              case _ if abiRetValType.isZST =>
                retByVal

              case t: SignatureType.Box =>
                // Variable-sized type
                val value = state(r.get)
                val ti = loadTypeInfo(t.base)
                val box = if (value.tpe.isTraceableRefType) value else createBox(t.base, value)
                AssignGeneric(t.base)(ti, retByVal, box)
                retByVal

              case SignatureType.Address =>
                // Type variable
                val value = state(r.get)
                val memType = if (retType.isInstanceOf[SignatureType.Box]) retType else SignatureType.Box(retType)
                StoreMemory(memType.toAsm, memType, atomic = false)(retByVal, value)
                value

              case _ =>
                assert(abiRetValType.isRecord)
                copy(abiRetValType, retByVal, state(r.get))
                retByVal
            }
          } else {
            r.get match {
              case r: CHIR.LocalVar =>
                val t = resolver.typeSig(r.tpe)
                if (t.isTraceableReference || t.isPrimitive) {
                  state(r)
                } else {
                  assert(!t.isRecord)
                  LoadMemory(t.toAsm, t, atomic = false)(state(r))
                }
            }
          }
        }
        val ret = block.blockEnd.asInstanceOf[Return]
        val proxy = ret.inValue
        assert(proxy.isInstanceOf[Proxy] && proxy.singleUse == ret)
        proxy.replaceBy(retVal)

      case e: CHIR.RaiseException =>
        assert(block.blockEnd.isInstanceOf[Halt])
        Throw(state(e.exceptionValue))

      case e: CHIR.Tuple =>
        val resTpe = e.resultTpe
        resTpe match {
          case t: CHIR.TupleType =>
            val tupleType = resolver.typeSig(resTpe).asInstanceOf[SignatureType.Tuple]
            state(e) = allocTuple(tupleType, e.elementValues.map(state.apply))

          case t: CHIR.EnumType =>
            import SignatureType.*
            (resolver.typeSig(resTpe): @unchecked) match {
              case _: ZeroSizedEnum =>
                state(e) = self.Void()

              case _: PrimitiveBasedEnum =>
                state(e) = e.elementValues.map(state.apply) match {
                  case Seq(c: IConst) => c
                }

              case enumType: ClassBasedEnum =>
                e.elementValues.map(state.apply) match {
                  case args@Seq(IConst(c), _*) =>
                    assert(c >= 0, c)
                    val constrName = resolver.classBasedEnumConstructorName(resolver.symName(t), c)
                    val constr = if (enumType.params.isEmpty) {
                      SignatureType.CangjieReference(constrName)
                    } else {
                      SignatureType.InstantiatedReference(constrName, enumType.params)
                    }
                    state(e) = allocEnumObject(constr, args)
                }

              case enumType: UnionBasedEnum =>
                e.elementValues.map(state.apply) match {
                  case args@Seq(IConst(c), _*) =>
                    assert(c >= 0, c)
                    val constrTypes = enumType.info.constructors(c).params
                    val tupleType = PackedTuple(UInt32 +: constrTypes)
                    state(e) = allocTuple(tupleType, args)
                }

              case enumType: OptionLikeEnum =>
                if (enumType.isNullableOption) {
                  state(e) = e.elementValues.map(state.apply) match {
                    case Seq(IConst(c)) => assert(c == 0 || c == 1, c); Null()
                    case Seq(IConst(c), x) => assert(c == 0 || c == 1, c); x
                  }
                } else if (enumType.someType.isVariableSizeType) {
                  val baseTypeInfo = loadTypeInfo(enumType.someType)
                  val optionTypeInfo = loadTypeInfo(enumType)
                  state(e) = e.elementValues.map(state.apply) match {
                    case Seq(IConst(c)) =>
                      assert(c == 0 || c == 1, c)
                      NewNoneOptionGeneric(enumType)(baseTypeInfo, optionTypeInfo)
                    case Seq(IConst(c), x) =>
                      assert(c == 0 || c == 1, c)
                      NewSomeOptionGeneric(enumType)(baseTypeInfo, optionTypeInfo, x)
                  }
                } else {
                  assert(!enumType.isVariableSizeType)
                  val mem = StackAlloc.Local(enumType, workaroundForNonZeroedTraceableRecords = true)
                  val payloadType = enumType.someType
                  val tagChain = fieldChain(enumType, Seq(0))
                  e.elementValues.map(state.apply) match {
                    case Seq(IConst(c)) =>
                      assert(c == 0 || c == 1, c)
                      StoreFieldSeq(maybeDerivedPtrBase(mem), mem, IConst(c), tagChain*)

                    case Seq(IConst(c), x) =>
                      assert(c == 0 || c == 1, c)
                      StoreFieldSeq(maybeDerivedPtrBase(mem), mem, IConst(c), tagChain*)
                      val payloadChain = fieldChain(enumType, Seq(1))
                      val lastFieldType = FieldSeqOperation.lastRef(payloadChain)
                      if (payloadType.isZST) {
                        // nothing to do
                      } else if (needsCopy(payloadType)) {
                        val addr = GetFieldSeqRef(maybeDerivedPtrBase(mem), mem, payloadChain*)
                        copy(payloadType, addr, x)
                      } else {
                        StoreFieldSeq(maybeDerivedPtrBase(mem), mem, x, payloadChain*)
                      }
                  }
                  state(e) = mem
                }
            }
        }

      case e: CHIR.Box =>
        val v = e.value
        val ValueSig(baseType) = v
        val base = state(v)
        val res = baseType match {
          case baseType: SignatureType.OptionLikeEnum =>
            if (baseType.someType.isVariableSizeType) {
              base
            } else {
              createBox(baseType, base)
            }
          case _ =>
            if (baseType.isVariableSizeType || baseType.isTraceableReference) {
              base
            } else {
              createBox(baseType, base)
            }
        }
        state(e) = res

      case e: (CHIR.UnboxToValue | CHIR.UnboxToRef | CHIR.CastToConcrete | CHIR.CastToGeneric) =>
        val base = state(e.value)
        val targetType = resolver.typeSig(e.targetTpe)
        val value = if (targetType.isZST) {
          Void()
        } else if (targetType.isRecord) {
          targetType match {
            case baseType: SignatureType.OptionLikeEnum if baseType.someType.isTypeVariable =>
              base
            case _ =>
              if (base.tpe.isTraceableRefType && !targetType.isVariableSizeType) {
                e match {
                  case _: CHIR.UnboxToRef => UnboxLea(targetType)(base)
                  case _ => UnboxRec(targetType)(loadTypeInfo(targetType), base)
                }
              } else {
                base
              }
          }
        } else if (targetType.isTraceableReference) {
          if (base.tpe.isTraceableRefType) {
            base
          } else {
            base match {
              case base: GetFieldSeqRef =>
                assert(base.resType.isVariableSizeType, s"non-VST GetFieldSeqRef result type: ${base.resType} in $base")
                LoadFieldSeq(base.baseRef, base.base, base.fields: _*)
              case base => shouldNotReachHere(s"unexpected cast base: $base")
            }
          }
        } else if (targetType.isTypeVariable) {
          if (base.tpe.isTraceableRefType) {
            base
          } else {
            val ValueSig(sig) = e.value
            Box(sig)(loadTypeInfo(sig), base)
          }
        } else {
          if (base.tpe.isTraceableRefType) {
            Unbox(targetType)(loadTypeInfo(targetType), base)
          } else {
            base
          }
        }
        state(e) = value

      case _: CHIR.GetException =>
        state(e) = state(catchProxy)

      case e: CHIR.RawArrayInitByValue =>
        val array = state(e.array)
        val (length, arrayType) = array match {
          case n: NewArray =>
            assert(n.lengths.size == 1)
            (n.lengths.head, n.allocType)
          case n: NewArrayGeneric => (n.length, n.allocType)
        }
        val len = state(e.size)
        val value = state(e.initValue)
        assert(length == len, s"RawArrayInitByValue($array, $len, $value)")
        if (arrayType.getArrayElemType.isZST) {
          stats.count(StatsKind.ArrayZeroingElimination, "Unit array zeroing eliminated on parsing", array)
        } else if (arrayType.getArrayElemType.isVariableSizeType) {
          CangjieArrayFillGeneric(arrayType)(array, value, loadTypeInfo(arrayType), loadTypeInfo(arrayType.getArrayElemType))
        } else {
          AJArrayFill(arrayType, arrayType.getArrayElemType)(array, value,
            if (arrayType.isRecordArray) maybeDerivedPtrBase(value) else DerivedPtr.Local())
        }

      case e: CHIR.RawArrayLiteralInit =>
        val array = state(e.array)
        val (length, arrayType) = array match {
          case n: NewArray =>
            assert(n.lengths.size == 1)
            (n.lengths.head, n.allocType)
          case n: NewArrayGeneric => (n.length, n.allocType)
        }
        val values = e.elementValues.map(state.apply)
        assert(length == LConst(values.size), s"RawArrayLiteralInit($array, $values)")
        if (arrayType.getArrayElemType.isZST) {
          // Nothing to do

        } else {
          // TODO: Support ArrayFill
          for ((value, idx) <- values.zipWithIndex) {
            arrayPut(arrayType, array, LConst(idx), value)
          }
        }

      case e: CHIR.VArray =>
        val arrayType = resolver.typeSig(e.resultTpe).asInstanceOf[SignatureType.VArray]
        val mem = StackAlloc.Local(arrayType)
        for ((value, index) <- e.elementValues.zipWithIndex) {
          varrayPut(arrayType, mem, LConst(index), state(value))
        }
        state(e) = mem

      case e: CHIR.VArrayBuilder =>
        val arrayType = resolver.typeSig(e.resultTpe).asInstanceOf[SignatureType.VArray]
        val mem: Node = if (arrayType.isZST) Void() else StackAlloc.Local(arrayType)
        val initializer = state(e.initializer)
        initializer match {
          case _: AnyNull =>
            if (!arrayType.elemType.isZST) {
              val value = state(e.initValue)
              val valueRef = if (arrayType.elemType.isPrimitive) DerivedPtr.Local() else maybeDerivedPtrBase(value)
              VArrayFill(arrayType)(maybeDerivedPtrBase(mem), mem, valueRef, value)
            }

          case _ =>
            val ValueSig(lambdaType) = e.initializer
            val vtable = asClassType(lambdaType).getCHIRVTable
            val extDef = vtable.extDefs(2) // at index 2 is a specialized function
            val vnum = 0 // there is only one function in the funcTable
            val entry = extDef.funcTable(vnum)

            assert(lambdaType.isCangjieLambdaSuper, lambdaType)
            assert(extDef.extType.instantiate(genericParams(lambdaType), Seq.empty) == lambdaType, lambdaType)

            val method = entry.impl.get
            val target = new MethodReference(method, MAK.VIRTUAL, CompiledType(lambdaType), vnum)
            val retType = arrayType.elemType

            import SpecialParameter.*
            target.methodType.specialParameters.elements.foreach {
              case RetByVal if retType.isRecord || retType.isZST =>
              case Receiver | OuterTypeInfo | SpecialParameter.ThisTypeInfo =>
              case special =>
                shouldNotReachHere(s"Unsupported VArray lambda special parameter $special in $target")
            }

            ensurePrepared(PreparationRequired.forInvoke(target))
            packageInitCheck(target.refClass)
            VArrayFillByLambda(arrayType, target)(maybeDerivedPtrBase(mem), mem, initializer)
        }
        state(e) = mem

      case e: CHIR.GetRTTI =>
        state(e) = ThisTypeInfoBy(state(e.obj))
    }

    private def staticFieldRef(globalVar: CHIR.GlobalVar)(implicit resolver: CHIRResolver): CangjieReferenceNode = {
      val symRefType = globalVar.declaringDef
        .map(d => asClassType(resolver.symType(d).get))
        .getOrElse(resolver.findClass(globalVar.packageName).get)

      val refType = fromSymType(symRefType)
      val name = resolver.symName(globalVar)
      val sig = resolver.typeSig(globalVar.tpe)
      val f = symRefType.findDeclaredFieldOrNull(xstr(name), sig) ensuring
        (_ != null, s"cannot find field '$name' with signature '${sig.toJETSignature}' in class '${symRefType.getName}'")

      FieldReferenceNode(CangjieFieldReference(f, refType, f.getType))
    }

    private def calcMethodRef(declType: SymClassType, refType: SignatureType, _name: String, func: CHIR.Func): MethodReference = {
      val isStatic = declType.isCangjiePackage || func.attributes.contains(Attribute.Static)
      val (sig, _, isCFunc, vararg) = resolver.functionSig(func, hasReceiver = !isStatic)

      // TODO: explain
      val isMut = func.attributes.contains(Attribute.Mut) || func.kind == CHIR.Func.Kind.StructCtor || func.kind == CHIR.Func.Kind.PrimalStructCtor
      val name = if (!isStatic && declType.isVariableSizeType && isMut && !_name.startsWith("_CM")) {
        resolver.mutWithoutTI(_name)
      } else {
        _name
      }

      val method = refType match {
        case refType: (SignatureType.InstantiatedType | SignatureType.CangjieEnum) =>
          val cparams = genericParams(refType)
          val lparams = Seq.empty[SignatureType] //FIXME
          declType.findDeclaredMethodOrNullWithSigEq(xstr(name), sig,
            (x, y) => x.instantiate(cparams, lparams) == y.instantiate(cparams, lparams))
        case _ =>
          // TODO: generic extend funcs
          declType.findDeclaredMethodOrNull(xstr(name), sig)

      }
      assert(method != null, s"cannot find method '$name' with signature '${sig.toJETSignature}' in class '${declType.getName}'")

      val mak =
        if (method.isCangjieMut) {
          MAK.MUT
        } else if (isStatic) {
          MAK.STATIC
        } else {
          MAK.SPECIAL
        }
      new MethodReference(method, mak, CompiledType(refType))
    }

    private def calcABIArgs(target: MethodReference, args: Seq[Node])(paramNode: SpecialParameter => Iterable[Node]): Seq[Node] = {
      val specialParams = target.methodType.specialParameters
      val startArgs = specialParams.specialParametersStart.flatMap(paramNode).toSeq
      val endArgs = specialParams.specialParametersEnd.flatMap(paramNode).toSeq
      // TODO: make it more systematic
      val genericParams = if (specialParams.contains(GenericFuncParams)) {
        paramNode(GenericFuncParams)
      } else {
        Seq.empty
      }
      startArgs ++ args ++ genericParams ++ endArgs
    }

    private def callMethod(target: MethodReference, outerTypeInfo: Option[SignatureType], thisType: Option[SignatureType], retType: SignatureType, _paramTypes: Seq[SignatureType], _args: Seq[Node], thisTypeInfo: Option[Node]): Node = {
      import SpecialParameter.*

      val (receiver, receiverType, args, paramTypes) = if (!target.hasMethod || target.method.isStatic) {
        (None, None, _args, _paramTypes)
      } else {
        (_args.headOption, _paramTypes.headOption, _args.tail, _paramTypes.tail)
      }

      lazy val nonMutReceiver = receiver.map {
        case rcv: Param if rootMethod.hasMutRecordParameter && rootMethod.getMutRecordArgIdx == rcv.num =>
          val rcvType = receiverType.get
          val field = createNoneReferenceNode(SignatureType.Tuple(Seq(rcvType)), rcvType)
          if (rcvType.isVariableSizeType) {
            LoadFieldSeq(maybeDerivedPtrBase(rcv), rcv, field, loadTypeInfo(rcvType))
          } else {
            LoadFieldSeq(maybeDerivedPtrBase(rcv), rcv, field)
          }
        case rcv => rcv
      }

      lazy val mutReceiver = receiver.map { rcv =>
        if (rcv.tpe.isTraceableRefType) {
          assert(receiverType.get.isVariableSizeType)
          UnboxLea(receiverType.get)(rcv)
        } else {
          // Need any dummy address here to simulate ZST record
          if (receiverType.get.isZST) LConst(0) else rcv
        }
      }

      def adjustArg(a: Node, from: SignatureType, to: SignatureType): Node = {
        (from, to) match {
          case (_: SignatureType.Box, _: SignatureType.Box) => a // no adjustment necessary
          case (from: SignatureType.Box, _) => shouldNotReachHere((from, to))

          case (from: SignatureType.TypeVariable, to: SignatureType.Box) => a
          case (from: SignatureType.OptionLikeEnum, to: SignatureType.Box) if from.someType.isTypeVariable => a
          case (from: SignatureType.OptionLikeEnum, to: SignatureType.Box) if from.isNullableOption =>
            Box(from)(loadTypeInfo(from), a)
          case (from, to: SignatureType.Box) if from.isTraceableReference || from.isVariableSizeType => a
          case (from, to: SignatureType.Box) => Box(from)(loadTypeInfo(from), a)

          case (_, _) => a
        }
      }

      val ugArgs = if (!target.methodType.isCVarArgs) {
        for ((a, (from, to)) <- args zip (paramTypes zip target.method.getSignature.parameterTypes.map(ABI.makeABISigType)))
          yield adjustArg(a, from, to)
      } else {
        args
      }

      lazy val abiRetValType = {
        val mt = target.methodType
        mt.parameterType(mt.getRetByValArgIdx)
      }

      var abiRetVal: Node = null
      val abiArgs = calcABIArgs(target, ugArgs) {
        case RetByVal =>
          abiRetVal = abiRetValType match {
            case _ if abiRetValType.isZST =>
              Void()

            case t: SignatureType.Box =>
              // Variable-sized type
              val box = SignatureType.Box(retType)
              if (box.containsTypeVariables) {
                NewGeneric(box)(loadTypeInfo(retType))
              } else {
                New(box)()
              }

            case SignatureType.Address =>
              // Type variable
              // TODO: prepareSRet
              val memType = ReferenceType.cangjieStdCoreObject.sigType
              val mem = StackAlloc.Local(memType, workaroundForNonZeroedTraceableRecords = true)
              val value = if (!retType.isInstanceOf[SignatureType.OptionLikeEnum] && retType.isTraceableReference) {
                Null()
              } else {
                val box = SignatureType.Box(retType)
                if (box.containsTypeVariables) {
                  NewGeneric(box)(loadTypeInfo(retType))
                } else {
                  New(box)()
                }
              }
              StoreMemory(memType.toAsm, memType, atomic = false)(mem, value)
              mem

            case _ =>
              assert(abiRetValType.isRecord)
              assert(retType.isRecord)
              StackAlloc.Local(retType, workaroundForNonZeroedTraceableRecords = true)
          }

          Seq(abiRetVal)
        case Receiver => nonMutReceiver.map(adjustArg(_, receiverType.get, target.methodType.parameterType(target.methodType.getReceiverArgIdx))) ensuring (_.nonEmpty)
        case SMutRecord => Seq(mutReceiver.get)
        case SMutObject => Seq(DerivedPtr.Proxy(mutReceiver.get))
        case OuterTypeInfo =>
          val t = outerTypeInfo.get
          if (t.isCangjieClosure) {
            Seq(ThisTypeInfoBy(nonMutReceiver.get))
          } else {
            Seq(loadTypeInfo(t))
          }
        case SpecialParameter.ThisTypeInfo =>
          Seq(thisTypeInfo.getOrElse(loadTypeInfo(thisType.get)))
        case GenericFuncParams =>
          target.asInstanceOf[InstantiatedMethodReference].instantiatedTypeParameters.map { t =>
            loadTypeInfo(t)
          }
        case x @ (MutRecord | MutObject) =>
          shouldNotReachHere(x)
      }

      ensurePrepared(PreparationRequired.forInvoke(target))

      packageInitCheck(target.refClass)

      val call = if (target.methodType.hasThisTypeInfoParameter && target.accessKind == MAK.STATIC_VIRTUAL) {
        if (target.refType.sigType.containsTypeVariables) {
          SaveCallRefTypeInfo(loadTypeInfo(target.refType.sigType))
        }
        InvokeVirtualStatic(target)(abiArgs: _*)
      } else {
        target.accessKind match {
          case MAK.VIRTUAL | MAK.INTERFACE =>
            SaveCallRefTypeInfo(loadTypeInfo(target.refType.sigType))
          case _ =>
        }
        Invoke(target)(abiArgs: _*)
      }

      val res = if (abiRetVal != null) {
        abiRetValType match {
          case _ if abiRetValType.isZST =>
            abiRetVal

          case t: SignatureType.Box =>
            // Variable-sized type
            retType match {
              case rt: SignatureType.OptionLikeEnum if rt.isNullableOption =>
                Unbox(retType)(loadTypeInfo(retType), abiRetVal)
              case _ if retType.isVariableSizeType =>
                abiRetVal
              case _ =>
                UnboxRec(retType)(loadTypeInfo(retType), abiRetVal)
            }

          case SignatureType.Address =>
            // Type variable
            // TODO: prepareSRet
            val memType = ReferenceType.cangjieStdCoreObject.sigType
            val obj = LoadMemory(memType.toAsm, memType, atomic = false)(abiRetVal)
            if (retType.isZST) {
              Void()
            } else if (retType.isVariableSizeType || (!retType.isInstanceOf[SignatureType.OptionLikeEnum] && retType.isTraceableReference)) {
              obj
            } else if (retType.isRecord) {
              UnboxRec(retType)(loadTypeInfo(retType), obj)
            } else {
              Unbox(retType)(loadTypeInfo(retType), obj)
            }

          case _ =>
            assert(abiRetValType.isRecord)
            abiRetVal
        }
      } else {
        call
      }
      if (retType.isShortIntegral) {
        BitFieldExtract.BFX(IntType, 0, retType.toAsm.sizeInBits, signExtension = false, res)
      } else {
        res
      }
    }

    private def inlinedCall(target: MethodReference)(args: Node*) = {
      assert(target.method.isAJInline, s"${target}")
      assert(!target.isInterfCall)
      Invoke(target)(args: _*)
    }

    private def genericParams(x: SignatureType): Seq[SignatureType] = CangjieEnumWrapper.skip(x) match {
      case x: SignatureType.InstantiatedType => x.instantiatedTypeParameters
      case x: SignatureType.CangjieEnum => x.params
      case _ => Seq.empty
    }

    private def fieldChain(host: SignatureType, path: Seq[Long], maybeBoxed: Boolean = false): Seq[Node] = {
      val fields = path.scanLeft[CangjieReferenceNode](null) { case (fr, idx) =>
        val refType = if (fr == null) host else fr.fieldType
        val fieldRefType = if (fr == null && maybeBoxed && host.isVariableSizeType) SignatureType.Box(host) else refType

        def fieldRef(idx: Long): CangjieReferenceNode = {
          val refClass = asClassType(refType)
          val allClassFields = (refClass +: refClass.getSuperClasses.toArray).reverse.flatMap(_.getDeclaredFields)
          val next = allClassFields.filterNot(_.isStatic).apply(idx.toInt)
          val fieldType = next.getType.instantiate(genericParams(refType), Seq.empty)
          createFieldReferenceNode(next, fieldRefType, fieldType, Some(idx))
        }

        refType match {
          case refType if refType.isCangjieLambda =>
            fieldRef(idx + 2) // First two fields are synthesized for lambda function pointers
          case refType: SignatureType.VArray =>
            createConstIndexNode(idx.toLong, refType, refType.elemType)
          case refType: SignatureType.Tuple =>
            val fieldType = refType.params(idx.toInt)
            createConstIndexNode(idx.toLong, fieldRefType, fieldType)
          case refType: SignatureType.PackedTuple =>
            val fieldType = refType.params(idx.toInt)
            createConstIndexNode(idx.toLong, fieldRefType, fieldType)
          case refType: SignatureType.OptionLikeEnum =>
            assert(!refType.isNullableOption && !refType.someType.isTypeVariable, refType)
            val fieldType = idx match {
              case 0 => SignatureType.Boolean
              case 1 => refType.someType
            }
            createConstIndexNode(idx.toLong, fieldRefType, fieldType)
          case refType: (SignatureType.ZeroSizedEnum | SignatureType.PrimitiveBasedEnum | SignatureType.UnionBasedEnum) =>
            shouldNotReachHere(refType)
          case refType =>
            fieldRef(idx)
        }
      }.drop(1) // drop first null value
      val lastFieldType = fields.last.fieldType
      if (lastFieldType.isVariableSizeType) {
        fields :+ loadTypeInfo(lastFieldType)
      } else {
        fields
      }
    }

    private def declaredFields(host: SignatureType): Seq[CangjieFieldReference] = {
      val hostClass = asClassType(host)
      val baseIdx = hostClass.getSuperClasses.map(_.getDeclaredFields.size).sum
      hostClass.getDeclaredFields.toSeq map { f =>
        CangjieFieldReference(baseIdx + f.getFieldIndex, f, host, f.getType.instantiate(genericParams(host), Seq.empty))
      }
    }

    /** A generic `Option<T>` field (`T` = type variable) is resolved by the CBC
      * engine as a record (the CBC format carries no generic bounds), while its
      * runtime representation is the collapsed nullable ref (`T <: Object` for
      * every stdlib-reachable atomic field). The engine therefore maps the
      * atomic access kind of such fields to REF and expects the *erased*
      * payload word as the value: extract it from the carrier before
      * store/swap (None is already a null payload). */
    private def eraseAtomicValue(field: CangjieFieldReference, value: Node): Node =
      field.fieldType match {
        case host: SignatureType.OptionLikeEnum if host.someType.isTypeVariable =>
          OptionPayloadGeneric(host)(loadTypeInfo(host.someType), loadTypeInfo(host), value)
        case _ => value
      }

    /** Wraps the erased payload word of an atomic load/swap on a generic
      * `Option<T>` field back into the option carrier. For the collapsed
      * representation `Some(null)` is `None` (the tag is derived from the
      * payload null-ness), so a plain Some construction covers both. */
    private def eraseAtomicResult(field: CangjieFieldReference, value: Node): Node =
      field.fieldType match {
        case host: SignatureType.OptionLikeEnum if host.someType.isTypeVariable =>
          NewSomeOptionGeneric(host)(loadTypeInfo(host.someType), loadTypeInfo(host), value)
        case _ => value
      }


    private def nullCheck(n: Node): Unit = {
      if (n.tpe.isTraceableRefType) {
        NullCheck(trusted = true)(n)
      }
    }

    /** Inserts package initialization check before load of global or static variable from another package. */
    private def packageInitCheck(klass: SymClassType): Unit = {
      val anotherPackage = klass.getCangjiePackage
      val thisPackage = method.getDeclaringClass.getCangjiePackage
      if (anotherPackage != null && anotherPackage != thisPackage) {
        PackageInitCheck(anotherPackage)()
      }
    }

    private def varrayGet(arrayType: SignatureType.VArray, array: Node, index: Node): Node = {
      val elemType = arrayType.elemType
      if (elemType.isZST) {
        Void()
      } else {
        val field = arrayIndex(arrayType, index)
        if (needsCopy(elemType)) {
          val local = StackAlloc.Local(elemType)
          val addr = GetFieldSeqRef(maybeDerivedPtrBase(array), array, field)
          copy(elemType, local, addr)
          local
        } else {
          LoadFieldSeq(maybeDerivedPtrBase(array), array, field)
        }
      }
    }

    private def varrayPut(arrayType: SignatureType.VArray, array: Node, index: Node, value: Node): Unit = {
      val elemType = arrayType.elemType
      if (!elemType.isZST) {
        val field = arrayIndex(arrayType, index)
        if (needsCopy(elemType)) {
          val addr = GetFieldSeqRef(maybeDerivedPtrBase(array), array, field)
          copy(elemType, addr, value)
        } else {
          StoreFieldSeq(maybeDerivedPtrBase(array), array, value, field)
        }
      }
    }

    private def allocEnumObject(objType: SignatureType, args: Seq[Node]): Node = {
      val obj = if (objType.containsTypeVariables) {
        NewGeneric(objType)(loadTypeInfo(objType))
      } else {
        New(objType)()
      }
      val superType = asClassType(objType).getSuperClassSig
      for ((arg, i) <- args.zipWithIndex) {
        val fields = fieldChain(objType, Seq(i))
        val lastField = FieldSeqOperation.lastRef(fields)
        val sig = lastField.fieldType
        if (sig.isZST) {
          // Nothing to do

        } else if (needsCopy(sig)) {
          val mem = GetFieldSeqRef(maybeDerivedPtrBase(obj), obj, fields: _*)
          copy(sig, mem, arg)

        } else {
          StoreFieldSeq(maybeDerivedPtrBase(obj), obj, arg, fields: _*)
        }
      }
      obj
    }

    private def allocTuple(tupleType: (SignatureType.Tuple | SignatureType.PackedTuple), args: Seq[Node]): Node = {
      val mem = if (tupleType.isVariableSizeType) {
        NewGeneric(tupleType)(loadTypeInfo(tupleType))
      } else {
        StackAlloc.Local(tupleType)
      }
      val params = tupleType match {
        case tupleType: SignatureType.Tuple => tupleType.params
        case tupleType: SignatureType.PackedTuple => tupleType.params
      }
      for (((arg, i), sig) <- args.zipWithIndex zip params) {
        val fields = fieldChain(tupleType, Seq(i.toLong), maybeBoxed = mem.tpe == TRefType)
        if (sig.isZST) {
          // Nothing to do

        } else if (!sig.isVariableSizeType && needsCopy(sig)) {
          val tupleField = GetFieldSeqRef(maybeDerivedPtrBase(mem), mem, fields*)
          copy(sig, tupleField, arg)
        } else {
          StoreFieldSeq(maybeDerivedPtrBase(mem), mem, arg, fields*)
        }
      }
      mem
    }

    private def typeInfoSigs(fields: Seq[CangjieReferenceNode]): Seq[SignatureType] = {
      fields.head.refType +: fields.map(_.fieldType)
    }

    private def typeInfos(fields: Seq[CangjieReferenceNode]): Seq[Node] = {
      typeInfoSigs(fields) map loadTypeInfo
    }

    private def writeBarrier(): Unit = {
      // FIXME
    }

    private def constString(str: String): Node = {
      val sigType = fromSymType(resolver.findClass("std.core:String").get)
      val xstring = currentInlineContext.method.getDeclaringClass.getConstString(xstr(str))

      val sa = StackAlloc.Local(sigType)
      InitStringRecord(sigType, isStatic = false, xstring)(sa)
      sa
    }

    private val helperPkgName = xstr("cangjie.runtime.cbcengine.helper")

    /** Looks up a cbcengine-helper method by name and arity, instantiates it, and calls it. */
    private def callHelperMethod(name: String, typeArgs: Seq[SignatureType], retType: SignatureType, paramTypes: Seq[SignatureType], args: Seq[Node]): Node = {
      val helperPkg = typeProvider.findClass(helperPkgName)
      assert(helperPkg != null, "cbcengine-helper package")
      val helper = helperPkg.getDeclaredMethods.find { m =>
        m.getName.contains(name) && m.getSignature.parameterTypes.size == paramTypes.size
      }.getOrElse(shouldNotReachHere(s"$name in cbcengine-helper"))
      val refType = fromSymType(helper.getDeclaringClass)
      val base = new MethodReference(helper, MAK.STATIC, CompiledType(refType))
      val target = if (typeArgs.nonEmpty) {
        base.toInstantiatedMethodReference(typeArgs, refType)
      } else {
        base
      }
      callMethod(target, Some(refType), None, retType, paramTypes, args, None)
    }

    private def lowerCheckedOverflowIntrinsic(kind: CHIR.Intrinsic.Kind, e: CHIR.Intrinsic, args: Seq[Node]): Node = {
      import CHIR.Intrinsic.Kind as IK
      val helperName = kind match {
        case IK.OverflowCheckedAdd => "checkedAdd"
        case IK.OverflowCheckedSub => "checkedSub"
        case IK.OverflowCheckedMul => "checkedMul"
        case IK.OverflowCheckedDiv => "checkedDiv"
        case IK.OverflowCheckedMod => "checkedMod"
        case IK.OverflowCheckedPow => "checkedPow"
        case IK.OverflowCheckedInc => "checkedInc"
        case IK.OverflowCheckedDec => "checkedDec"
        case IK.OverflowCheckedNeg => "checkedNeg"
        case _ => shouldNotReachHere(kind)
      }
      val opt = resolver.typeSig(e.resultTpe)
      val intSig = opt.asInstanceOf[SignatureType.OptionLikeEnum].someType
      val (typeArgs, paramTypes) = kind match {
        case IK.OverflowCheckedPow => (Seq.empty, Seq(SignatureType.Int64, SignatureType.UInt64))
        case IK.OverflowCheckedInc | IK.OverflowCheckedDec | IK.OverflowCheckedNeg => (Seq(intSig), Seq(intSig))
        case _ => (Seq(intSig), Seq(intSig, intSig))
      }
      callHelperMethod(helperName, typeArgs, opt, paramTypes, args)
    }

    private def lowerUnaryOverflowIntrinsic(method: Method, e: CHIR.Intrinsic, kind: CHIR.Intrinsic.Kind, args: Seq[Node]): Node = {
      import CHIR.Intrinsic.Kind as IK
      val intSig = resolver.typeSig(e.resultTpe).asInstanceOf[SignatureType.Integral]
      val tpe = ValueType.fromSig(intSig)
      val signed = intSig.signed
      val width = intSig.toAsm.width
      val x = CheckedOp.normalizeArg(tpe, width, signed, args.head)
      val one = CheckedOp.normalizeArg(tpe, width, signed, IntegralConst(tpe)(1))
      val zero = CheckedOp.normalizeArg(tpe, width, signed, IntegralConst(tpe)(0))
      val managed = method.isManaged
      kind match {
        case IK.OverflowWrappingInc => Add(x, one)
        case IK.OverflowWrappingDec => Sub(x, one)
        case IK.OverflowWrappingNeg => Neg(tpe)(x)
        case IK.OverflowThrowingInc => CheckedOp(tpe, width, CheckedOp.Kind.ADD, signed, managed)(x, one)
        case IK.OverflowThrowingDec => CheckedOp(tpe, width, CheckedOp.Kind.SUB, signed, managed)(x, one)
        case IK.OverflowThrowingNeg => CheckedUnary(tpe, AsmType.integral(width, signed), CheckedUnary.Kind.Neg)(x)
        case IK.OverflowSaturatingInc => SaturatingOp(tpe, width, SaturatingOp.Kind.ADD, signed)(x, one)
        case IK.OverflowSaturatingDec => SaturatingOp(tpe, width, SaturatingOp.Kind.SUB, signed)(x, one)
        case IK.OverflowSaturatingNeg => SaturatingOp(tpe, width, SaturatingOp.Kind.SUB, signed)(zero, x)
        case _ => shouldNotReachHere(kind)
      }
    }

    private def lowerBinaryOverflowIntrinsic(method: Method, e: CHIR.Intrinsic, kind: CHIR.Intrinsic.Kind, args: Seq[Node]): Node = {
      import CHIR.Intrinsic.Kind as IK
      val intSig = resolver.typeSig(e.resultTpe).asInstanceOf[SignatureType.Integral]
      val tpe = ValueType.fromSig(intSig)
      val signed = intSig.signed
      val nbits = intSig.bits
      val width = intSig.toAsm.width
      val l = CheckedOp.normalizeArg(tpe, width, signed, args.head)
      val r = CheckedOp.normalizeArg(tpe, width, signed, args(1))
      val managed = method.isManaged
      kind match {
        case IK.OverflowWrappingAdd => Add(l, r)
        case IK.OverflowWrappingSub => Sub(l, r)
        case IK.OverflowWrappingMul => Mul(l, r)
        case IK.OverflowWrappingDiv => DivisorCheck()(r); IDivRemOp(tpe, isUnsigned = !signed, isDiv = true)(l, r)
        case IK.OverflowWrappingMod => DivisorCheck()(r); IDivRemOp(tpe, isUnsigned = !signed, isDiv = false)(l, r)
        case IK.OverflowWrappingPow => assert(tpe == LongType); Pow(l, r)
        case IK.OverflowThrowingAdd => CheckedOp(tpe, width, CheckedOp.Kind.ADD, signed, managed)(l, r)
        case IK.OverflowThrowingSub => CheckedOp(tpe, width, CheckedOp.Kind.SUB, signed, managed)(l, r)
        case IK.OverflowThrowingMul => CheckedOp(tpe, width, CheckedOp.Kind.MUL, signed, managed)(l, r)
        case IK.OverflowThrowingPow => assert(tpe == LongType); CheckedOp(tpe, width, CheckedOp.Kind.POW, signed, managed)(l, r)
        case IK.OverflowThrowingDiv if signed => CheckedOp(tpe, width, CheckedOp.Kind.DIV, signed, managed)(l, r)
        case IK.OverflowThrowingDiv => DivisorCheck()(r); IDivRemOp(tpe, isUnsigned = true, isDiv = true)(l, r)
        case IK.OverflowThrowingMod => DivisorCheck()(r); IDivRemOp(tpe, isUnsigned = !signed, isDiv = false)(l, r)
        case IK.OverflowSaturatingAdd => SaturatingOp(tpe, width, SaturatingOp.Kind.ADD, signed)(l, r)
        case IK.OverflowSaturatingSub => SaturatingOp(tpe, width, SaturatingOp.Kind.SUB, signed)(l, r)
        case IK.OverflowSaturatingMul => SaturatingOp(tpe, width, SaturatingOp.Kind.MUL, signed)(l, r)
        case IK.OverflowSaturatingDiv => DivisorCheck()(r); SaturatingOp(tpe, width, SaturatingOp.Kind.DIV, signed)(l, r)
        case IK.OverflowSaturatingMod => DivisorCheck()(r); SaturatingOp(tpe, width, SaturatingOp.Kind.MOD, signed)(l, r)
        case IK.OverflowSaturatingPow => assert(nbits == 64); SaturatingOp(tpe, width, SaturatingOp.Kind.POW, signed)(l, r)
        case _ => shouldNotReachHere(kind)
      }
    }

    private def lowerThrowingMod(tpe: Type, width: Width, signed: Boolean, managed: Boolean)(l: Node, r: Node): Node = {
      if (signed) {
        // There is no checked remainder op, so the signed remainder is computed
        // via the division identity `l % r == l - (l / r) * r`: the checked division
        // raises OverflowException for the only overflowing case `min % -1`, and a
        // zero divisor raises ArithmeticException, matching cjc semantics.
        val q = CheckedOp(tpe, width, CheckedOp.Kind.DIV, signed, managed)(l, r)
        Sub(l, Mul(r, q))
      } else {
        // Unsigned remainder cannot overflow, only division by zero has to be checked.
        DivisorCheck()(r)
        IDivRemOp(tpe, isUnsigned = true, isDiv = false)(l, r)
      }
    }

  }

  private def loadFieldRefTypeInfo(refType: SignatureType): Node = {
    val layoutType = refType match {
      case t: SignatureType.Box => t.base
      case t => t
    }
    loadTypeInfo(layoutType)
  }

  private def needsCopy(sig: SignatureType): Boolean = {
    sig.isRecord
  }

  private def copy(sig: SignatureType, to: Node, from: Node): Node = {
    assert(sig.isRecord, sig)
    if (sig.containsTypeVariables) {
      CopyStructureGeneric(sig)(maybeDerivedPtrBase(to), to, maybeDerivedPtrBase(from), from, loadTypeInfo(sig))
    } else {
      CopyStructure(sig)(maybeDerivedPtrBase(to), to, maybeDerivedPtrBase(from), from)
    }
  }

  private def arrayPut(arrayType: SignatureType, array: Node, idx: Node, value: Node): Unit = {
      val elemType = arrayType.getArrayElemType
      if (!elemType.isZST) {
        val field = arrayIndex(arrayType, idx)
        if (elemType.isVariableSizeType) {
          StoreFieldSeq(maybeDerivedPtrBase(array), array, value, field, loadTypeInfo(elemType))
        } else if (needsCopy(elemType)) {
          val addr = GetFieldSeqRef(maybeDerivedPtrBase(array), array, field)
          copy(elemType, addr, value)
        } else {
          StoreFieldSeq(maybeDerivedPtrBase(array), array, value, field)
        }
      }
    }

    private def arrayGet(arrayType: SignatureType, array: Node, idx: Node): Node = {
      val elemType = arrayType.getArrayElemType
      if (elemType.isZST) {
        Void()
      } else {
        val field = arrayIndex(arrayType, idx)
        if (elemType.isVariableSizeType) {
          LoadFieldSeq(maybeDerivedPtrBase(array), array, field, loadTypeInfo(elemType))
        } else if (needsCopy(elemType)) {
          val local = StackAlloc.Local(elemType)
          val addr = GetFieldSeqRef(maybeDerivedPtrBase(array), array, field)
          copy(elemType, local, addr)
          local
        } else {
          LoadFieldSeq(maybeDerivedPtrBase(array), array, field)
        }
      }
    }

    private def arrayIndex(arrayType: SignatureType, index: Node): CangjieReferenceNode = index match {
      case IntegralConst(i) => createConstIndexNode(i, arrayType, arrayType.getArrayElemType)
      case _ => createIndexNode(index, arrayType, arrayType.getArrayElemType)
    }

  private def createNoneReferenceNode(refType: SignatureType, fieldType: SignatureType): CangjieReferenceNode = {
    if (refType.isVariableLayoutType) {
      FieldReferenceNodeGeneric(CangjieFieldReference(refType, fieldType))(loadFieldRefTypeInfo(refType))
    } else {
      FieldReferenceNode(CangjieFieldReference(refType, fieldType))
    }
  }

  private def createFieldReferenceNode(field: Field, refType: SignatureType, fieldType: SignatureType, idx: Option[Long] = None): CangjieReferenceNode = {
    if (refType.isVariableLayoutType) {
      FieldReferenceNodeGeneric(CangjieFieldReference(field, refType, fieldType))(loadFieldRefTypeInfo(refType))
    } else {
      idx match {
        case Some(i) => FieldReferenceNode(CangjieFieldReference(i, field, refType, fieldType))
        case None => FieldReferenceNode(CangjieFieldReference(field, refType, fieldType))
      }
    }
  }

  private def createConstIndexNode(idx: Long, refType: SignatureType, fieldType: SignatureType): CangjieReferenceNode = {
    if (refType.containsTypeVariables) {
      ConstIndexGeneric(idx, refType, fieldType)(loadTypeInfo(refType))
    } else {
      ConstIndexFieldReference(idx, refType, fieldType)
    }
  }

  private def createIndexNode(idx: Node, refType: SignatureType, fieldType: SignatureType): CangjieReferenceNode = {
    if (refType.containsTypeVariables) {
      IndexFieldReferenceGeneric(refType, fieldType)(idx, loadTypeInfo(refType))
    } else {
      IndexFieldReference(refType, fieldType)(idx)
    }
  }

  private def maybeDerivedPtrBase(rcv: Node): Node = DerivedPtr.Proxy.resolve(rcv)

  private def resolveDerivedPtrProxies(): Unit = {
    // Small simplify-like loop to eliminate all proxies
    for (n <- all[DerivedPtr.Proxy].toList) {
      val r = DerivedPtr.Proxy.resolve(n.rec)
      n.replaceBy(r)
    }

    assert(all[DerivedPtr.Proxy].isEmpty,
      s"there should be no alive DerivedPtr.Proxy nodes after parsing:" +
        s"${all[DerivedPtr.Proxy].map(_.rec).map(ReinterpretCast.skip).toSeq}")
  }

  private def isInMemory(v: Node): Boolean = v match {
    case _: StackAlloc | _: GetFieldSeqRef | _: GetStaticFieldSeqRef => true
    case _ => false
  }

  private def resolveInoutParams()(implicit resolver: CHIRResolver): Unit = {
    for (n <- all[InoutParam].toList) {
      val ValueSig(sig) = n.chirArg
      replaceByCode(n) {
        if (sig.isZST) {
          LConst(0)
        } else if (sig.isPrimitive && !isInMemory(n.value)) {
          val slot = StackAlloc.Local(sig)
          StoreMemory(sig.toAsm, sig, atomic = false)(slot, n.value)
          slot
        } else {
          n.value
        }
      }
    }
  }

  private def createBox(base: SignatureType, value: Node): Node = {
    if (base.isVariableSizeType) {
      LoadFieldSeq(maybeDerivedPtrBase(value), value, createNoneReferenceNode(base, base), loadTypeInfo(base))
    } else {
      Box(base)(loadTypeInfo(base), value)
    }
  }

  private def typeSize(t: SignatureType): Node = {
    // TODO: Strength-reduce generic nodes to non-generic versions when specialization makes
    // their type arguments known, including after future inlining, instead of relying on parser checks.
    if (t.containsTypeVariables) {
      TypeSizeGeneric(loadTypeInfo(t))
    } else if (t.isRecord) {
      TypeSize(t)
    } else {
      LConst(t.symKindErased.size)
    }
  }

  private def typeAlign(t: SignatureType): Node = {
    if (t.containsTypeVariables) {
      TypeAlignGeneric(loadTypeInfo(t))
    } else if (t.isRecord) {
      TypeAlign(t)
    } else {
      LConst(t.symKindErased.alignment)
    }
  }

  private def loadTypeInfo(t: SignatureType): Node = {
    if (t.containsTypeVariables) {
      import SignatureType.*
      t match {
        case t: ClassTypeVariable =>
          if (rootMethod.getDeclaringClass.isCangjiePackage) {
            genericTypeInfoParam(t.idx)
          } else {
            GenericTypeArg(t.idx)(outerTypeInfoParam())
          }
        case SignatureType.ThisTypeInfo =>
          if (rootMethod.getMethodType.hasThisTypeInfoParameter) {
            rootMethodParam(rootMethod.getMethodType.getThisTypeInfoArgIdx)
          } else if (rootMethod.getMethodType.hasReceiverParameter) {
            ThisTypeInfoBy(rootMethodParam(rootMethod.getMethodType.getReceiverArgIdx))
          } else {
            shouldNotReachHere(
              s"ThisTypeInfo is not available in ${rootMethod.getDeclaringClass.getName}.${rootMethod.getName}"
            )
          }
        case t: LocalTypeVariable => genericTypeInfoParam(t.idx)
        case t: InstantiatedType  => LoadTypeInfoGeneric(t)(t.instantiatedTypeParameters.map(loadTypeInfo): _*)
        case t: ArraySlice        => LoadTypeInfoGeneric(t)(loadTypeInfo(t.elemType))
        case t: CangjieArray      => LoadTypeInfoGeneric(t)(loadTypeInfo(t.elemType))
        case t: VArray            => LoadTypeInfoGeneric(t)(loadTypeInfo(t.elemType))
        case t: Tuple             => LoadTypeInfoGeneric(t)(t.params.map(loadTypeInfo): _*)
        case t: CangjieEnum       => LoadTypeInfoGeneric(t)(t.params.map(loadTypeInfo): _*)
        case t: SignatureType.Box => loadTypeInfo(t.base)
        case t: CPointer          => LoadTypeInfoGeneric(t)(loadTypeInfo(t.pointee.asInstanceOf[SignatureType]))
        case t => shouldNotReachHere(t)
      }
    } else {
      LoadTypeInfo(t)
    }
  }

  private def genericTypeInfoParam(idx: Int): Node = {
    assert(rootMethod.getMethodType.hasGenericFuncParams)
    rootMethodParam(rootMethod.getMethodType.getGenericFuncParamsStartIdx(rootMethod.getGenericInfo.constraints.size) + idx)
  }

  private def outerTypeInfoParam(): Node = {
    assert(rootMethod.getMethodType.hasOuterTypeInfoParameter)
    rootMethodParam(rootMethod.getMethodType.getOuterTypeInfoArgIdx)
  }

}
