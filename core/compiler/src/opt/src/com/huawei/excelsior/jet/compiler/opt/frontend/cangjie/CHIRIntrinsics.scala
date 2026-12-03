/*
 * Copyright (c) Huawei Technologies Co., Ltd. 2026. All rights reserved.
 * This source file is part of the Cangjie project, licensed under Apache-2.0
 * with Runtime Library Exception.
 *
 * See https://cangjie-lang.cn/pages/LICENSE for license information.
 */

package com.huawei.excelsior.jet.compiler.opt.frontend.cangjie

import com.huawei.excelsior.jet.compiler.abi.ABI
import com.huawei.excelsior.jet.compiler.opt.ir.Universe
import com.huawei.excelsior.jet.compiler.symlevel.MethodReferenceAccessKind.STATIC
import com.huawei.excelsior.jet.compiler.symlevel.{MethodReference, MethodSignature, MethodType, SignatureType}

import scala.PartialFunction.condOpt

trait CHIRIntrinsics { self: Universe =>
  import CHIRIntrinsics.CJIntrinsicType

  /** Factory for cangjie intrinsics that should be generated as call to some runtime function.
   *
   * To add a new intrinsic, add its runtime symbol to `CJIntrinsicType` and a factory with its call signature.
   *
   * The signature is the source one. Hidden ABI parameters are derived from `ABI.Description`.
   */
  object CJIntrinsic {
    import SignatureType.*

    private def intrinsic(intrinsic: CJIntrinsicType, signature: MethodSignature,
                          desc: ABI.Description = ABI.Description())(args: Node*) = {
      val (abiSig, specialParams) = ABI.makeABISignature(signature, desc)
      val mt = MethodType(abiSig, specialParams)
      val mr = new MethodReference(mt, STATIC)
      val target = CJIntrinsicTarget(intrinsic)()
      Call(mr)(target +: args: _*)
    }

    /** `extern "C" void* MCC_AcquireRawData(const ArrayRef array, bool* isCopy)`
     * {{{
     * // Return the raw pointer of input array object, isCopy records whether memory copy occurs.
     * // If GC is running, try to copy the payload of array and return the copy data pointer, isCopy set true
     * // If copy failed, just return the content pointer of real array, isCopy set false,
     * // but can't return until GC finish current work.
     * }}}
     */
    def acquireRawData(arrayElemType: SignatureType)(array: Node, isCopy: Node): Node = {
      val signature = MethodSignature(CangjieArray(arrayElemType), CPointer(AddrUInt))(CPointer(arrayElemType))
      intrinsic(CJIntrinsicType.AcquireRawData, signature)(array, isCopy)
    }

    /** `extern "C" void MCC_ReleaseRawData(ArrayRef array, void* rawPtr)`
     * {{{
     * // Release the raw pointer
     * }}}
     */
    def releaseRawData(elemType: SignatureType)(array: Node, cpointer: Node): Node = {
      val signature = MethodSignature(CangjieArray(elemType), CPointer(elemType))(SignatureType.Void)
      intrinsic(CJIntrinsicType.ReleaseRawData, signature)(array, cpointer)
    }

    def exclusiveScope(executorType: SignatureType, closureType: SignatureType)(executor: Node, closure: Node): Node = {
      val signature = MethodSignature(executorType, closureType)(SignatureType.Void)
      intrinsic(CJIntrinsicType.ExclusiveScope, signature)(executor, closure)
    }

    /** `extern "C" ArrayRef CJ_MCC_FillInStackTrace(const TypeInfo* arrayInfo, const ArrayRef exceptionMessage)`
     * {{{
     * // Record lite frame infos of the current stack and return them as a fresh array whose
     * // TypeInfo is `arrayInfo`. Each frame contains three 64-bit words: pc, startpc, and funcDesc.
     * // The array is allocated by the runtime itself, hence `arrayInfo` instead of an array.
     * }}}
     */
    def fillInStackTrace(arrayType: SignatureType.CangjieArray)(arrayInfo: Node, msgArray: Node): Node = {
      intrinsic(CJIntrinsicType.FillInStackTrace,
        MethodSignature(CPointer(AddrUInt), CangjieArray(UInt8))(arrayType))(arrayInfo, msgArray)
    }

    /** `extern "C" StackTraceData CJ_MCC_DecodeStackTrace(uint64_t ip, uint64_t pc, uint64_t funcDesc, const TypeInfo* charArray)`
     * {{{
     * // Decode one recorded frame into a `StackTraceData` record. The record is returned
     * // through the hidden `RetByVal` pointer derived by `ABI.makeABISignature`.
     * // Character arrays of the decoded names are allocated with `charArray` as their TypeInfo.
     * }}}
     */
    def decodeStackTrace(recordType: SignatureType)(sret: Node, ip: Node, pc: Node, funcDesc: Node, charArrayInfo: Node): Node = {
      intrinsic(CJIntrinsicType.DecodeStackTrace,
        MethodSignature(UInt64, UInt64, UInt64, CPointer(AddrUInt))(recordType))(
        sret, ip, pc, funcDesc, charArrayInfo)
    }

    /** `extern "C" void CJ_MCC_FutureInit(void* ptr)`
     * {{{
     * // Initialize the runtime-side synchronization storage of the future: completion flag,
     * // waitqueue and spin lock. The storage belongs to the runtime, not the CHIR fields.
     * // Unit.Type is empty there, so use Void to avoid adding a hidden Unit sret.
     * }}}
     */
    def futureInit(futureType: SignatureType)(future: Node): Node = {
      intrinsic(CJIntrinsicType.FutureInit, MethodSignature(futureType)(SignatureType.Void))(future)
    }

    /** `extern "C" bool CJ_MCC_FutureIsComplete(const void* ptr)`
     * {{{
     * // Load the completion flag of the future.
     * }}}
     */
    def futureIsComplete(futureType: SignatureType)(future: Node): Node = {
      intrinsic(CJIntrinsicType.FutureIsComplete, MethodSignature(futureType)(Boolean))(future)
    }

    /** `extern "C" void CJ_MCC_FutureWait(const void* ptr, int64_t timeout)`
     * {{{
     * // Block the current thread on the future waitqueue until the future completes
     * // or the nanosecond timeout expires.
     * }}}
     */
    def futureWait(futureType: SignatureType)(future: Node, timeout: Node): Node = {
      intrinsic(CJIntrinsicType.FutureWait, MethodSignature(futureType, Int64)(SignatureType.Void))(future, timeout)
    }

    /** `extern "C" void CJ_MCC_FutureNotifyAll(void* ptr)`
     * {{{
     * // Wake all threads waiting on the future waitqueue.
     * }}}
     */
    def futureNotifyAll(futureType: SignatureType)(future: Node): Node = {
      intrinsic(CJIntrinsicType.FutureNotifyAll, MethodSignature(futureType)(SignatureType.Void))(future)
    }

    /** `extern "C" int CJ_MCC_MutexInit(void* ptr)`
     * {{{
     * // Initialize the semaphore backing the mutex and return the raw
     * // creation status: 0 on success, an error code otherwise. std.sync
     * // declares the result as Bool and throws on true, so the polarity
     * // is inverted: success is observed as false, failure as true.
     * }}}
     */
    def mutexInit(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexInit, MethodSignature(mutexType)(Boolean))(mutex)
    }

    /** `extern "C" void CJ_MCC_MutexLock(void* ptr)`
     * {{{
     * // Lock the mutex. Native LLVM emits an inline fast path and forwards
     * // only the contended case to CJ_MCC_MutexLockSlowPath; CBC emits no
     * // fast path, so the full exported CJ_MCC_MutexLock is used, which
     * // includes the fast-path handling itself.
     * }}}
     */
    def mutexLock(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexLock, MethodSignature(mutexType)(SignatureType.Void))(mutex)
    }

    /** `extern "C" bool CJ_MCC_MutexTryLock(void* ptr)`
     * {{{
     * // Try to lock the mutex without blocking and report whether it succeeded.
     * }}}
     */
    def mutexTryLock(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexTryLock, MethodSignature(mutexType)(Boolean))(mutex)
    }

    /** `extern "C" bool CJ_MCC_MutexCheckStatus(const void* ptr)`
     * {{{
     * // Report whether the mutex is currently held by the calling thread.
     * // std.sync checks it before unlock/wait/notify and throws
     * // IllegalSynchronizationStateException when it is false.
     * }}}
     */
    def mutexCheckStatus(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexCheckStatus, MethodSignature(mutexType)(Boolean))(mutex)
    }

    /** `extern "C" void CJ_MCC_MutexUnlock(void* ptr)`
     * {{{
     * // Unlock the mutex and wake a waiter, if any.
     * }}}
     */
    def mutexUnlock(mutexType: SignatureType)(mutex: Node): Node = {
      intrinsic(CJIntrinsicType.MutexUnlock, MethodSignature(mutexType)(SignatureType.Void))(mutex)
    }

    /** `extern "C" int CJ_MCC_WaitQueueForMonitorInit(void* ptr)`
     * {{{
     * // Initialize the runtime-side waitqueue of the monitor; the exported
     * // prototype returns the creation status as int: 0 on success. The
     * // result is observed as Bool with inverted polarity (failure is true).
     * // Uses the monitor-specific initializer, distinct from
     * // CJ_MCC_WaitQueueInit used for MultiConditionMonitor conditions.
     * }}}
     */
    def monitorInit(monitorType: SignatureType)(monitor: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorInit, MethodSignature(monitorType)(Boolean))(monitor)
    }

    /** `extern "C" int CJ_MCC_WaitQueueInit(void* ptr)`
     * {{{
     * // Initialize the runtime-side waitqueue storage; the exported
     * // prototype returns the creation status as int: 0 on success. The
     * // result is observed as Bool with inverted polarity (failure is true).
     * }}}
     */
    def waitQueueInit(waitQueueType: SignatureType)(waitQueue: Node): Node = {
      intrinsic(CJIntrinsicType.WaitQueueInit, MethodSignature(waitQueueType)(Boolean))(waitQueue)
    }

    /** `extern "C" bool CJ_MCC_MonitorWait(const void* ptr, int64_t timeout)`
     * {{{
     * // Release the monitor and block the current thread on its waitqueue
     * // until notified or the nanosecond timeout expires; the Bool result is
     * // the runtime wait outcome.
     * // Moitior* retains the CHIR enum's spelling.
     * }}}
     */
    def monitorWait(monitorType: SignatureType)(monitor: Node, timeout: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorWait, MethodSignature(monitorType, Int64)(Boolean))(monitor, timeout)
    }

    /** `extern "C" void CJ_MCC_MonitorNotify(void* ptr)`
     * {{{
     * // Wake one thread waiting on the monitor waitqueue.
     * }}}
     */
    def monitorNotify(monitorType: SignatureType)(monitor: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorNotify, MethodSignature(monitorType)(SignatureType.Void))(monitor)
    }

    /** `extern "C" void CJ_MCC_MonitorNotifyAll(void* ptr)`
     * {{{
     * // Wake all threads waiting on the monitor waitqueue.
     * }}}
     */
    def monitorNotifyAll(monitorType: SignatureType)(monitor: Node): Node = {
      intrinsic(CJIntrinsicType.MonitorNotifyAll, MethodSignature(monitorType)(SignatureType.Void))(monitor)
    }

    /** `extern "C" bool CJ_MCC_MultiConditionMonitorWait(const void* ptr, void* waitQueue, int64_t timeout)`
     * {{{
     * // Release the monitor and block the current thread on the waitqueue of
     * // the given condition until notified or the nanosecond timeout expires.
     * // The waitqueue reference is extracted by the std.sync body; the
     * // intrinsic receives it directly, not the ConditionID record.
     * }}}
     */
    def multiConditionWait(monitorType: SignatureType, waitQueueType: SignatureType)(monitor: Node, waitQueue: Node, timeout: Node): Node = {
      intrinsic(CJIntrinsicType.MultiConditionWait, MethodSignature(monitorType, waitQueueType, Int64)(Boolean))(monitor, waitQueue, timeout)
    }

    /** `extern "C" void CJ_MCC_MultiConditionMonitorNotify(void* ptr, const void* waitQueue)`
     * {{{
     * // Wake one thread waiting on the condition waitqueue.
     * }}}
     */
    def multiConditionNotify(monitorType: SignatureType, waitQueueType: SignatureType)(monitor: Node, waitQueue: Node): Node = {
      intrinsic(CJIntrinsicType.MultiConditionNotify, MethodSignature(monitorType, waitQueueType)(SignatureType.Void))(monitor, waitQueue)
    }

    /** `extern "C" void CJ_MCC_MultiConditionMonitorNotifyAll(void* ptr, const void* waitQueue)`
     * {{{
     * // Wake all threads waiting on the condition waitqueue.
     * }}}
     */
    def multiConditionNotifyAll(monitorType: SignatureType, waitQueueType: SignatureType)(monitor: Node, waitQueue: Node): Node = {
      intrinsic(CJIntrinsicType.MultiConditionNotifyAll, MethodSignature(monitorType, waitQueueType)(SignatureType.Void))(monitor, waitQueue)
    }

    /** `extern "C" void CJ_MRT_Sleep(int64_t ns)`
     * {{{
     * // Sleep the current thread for ns nanoseconds; non-positive ns just yields.
     * }}}
     */
    def sleep(timeout: Node): Node = {
      intrinsic(CJIntrinsicType.Sleep, MethodSignature(Int64)(SignatureType.Void))(timeout)
    }

    /** `extern "C" void CJ_MCC_SetCurrentCJThreadObject(void* ptr)`
     * {{{
     * // Attach the std.core Thread object to the current runtime thread.
     * }}}
     */
    def setThreadObject(threadType: SignatureType)(thread: Node): Node = {
      intrinsic(CJIntrinsicType.SetThreadObject, MethodSignature(threadType)(SignatureType.Void))(thread)
    }

    /** `extern "C" bool CJ_MCC_IsThreadObjectInited()`
     * {{{
     * // Whether the current runtime thread has a std.core Thread object attached.
     * }}}
     */
    def isThreadObjectInited(): Node = {
      intrinsic(CJIntrinsicType.IsThreadObjectInited, MethodSignature()(Boolean))()
    }

    /** `extern "C" void* CJ_MCC_GetCurrentCJThreadObject()`
     * {{{
     * // Return the std.core Thread object attached to the current runtime thread.
     * }}}
     */
    def getThreadObject(threadType: SignatureType)(): Node = {
      intrinsic(CJIntrinsicType.GetThreadObject, MethodSignature()(threadType))()
    }

    /** `extern "C" ArrayRef CJ_MCC_GetAllThreadSnapshot(const TypeInfo* arraySnapshot, const TypeInfo* arrayStackTrace, const TypeInfo* charArray)`
     * {{{
     * // Stop the world, unwind every running thread and return a fresh ArrayRef of
     * // ThreadSnapshotInfo records allocated with arraySnapshot. Each record's stack trace
     * // is decoded into StackTraceData allocated with arrayStackTrace, name characters
     * // are allocated with charArray.
     * }}}
     */
    def dumpAllThreadsInfo(arrayType: CangjieArray)(arraySnapshot: Node, arrayStackTrace: Node, charArray: Node): Node = {
      intrinsic(CJIntrinsicType.DumpAllThreadsInfo,
        MethodSignature(CPointer(AddrUInt), CPointer(AddrUInt), CPointer(AddrUInt))(arrayType))(
        arraySnapshot, arrayStackTrace, charArray)
    }

    /** `extern "C" ThreadSnapshot CJ_MCC_GetCurrentThreadSnapshot(const TypeInfo* arrayStackTrace, const TypeInfo* charArray)`
     * {{{
     * // Snapshot of the current thread: stack frames decoded into StackTraceData allocated
     * // with arrayStackTrace, name characters allocated with charArray.
     * // Like decodeStackTrace, the record result is passed through the ABI's hidden sret.
     * }}}
     */
    def dumpCurrentThreadInfo(recordType: SignatureType)(sret: Node, arrayStackTrace: Node, charArray: Node): Node = {
      intrinsic(CJIntrinsicType.DumpCurrentThreadInfo,
        MethodSignature(CPointer(AddrUInt), CPointer(AddrUInt))(recordType))(
        sret, arrayStackTrace, charArray)
    }

    /** `extern "C" size_t CJ_MCC_GetCJThreadNumber()`
     * Return the number of Cangjie threads in all scheduler states.
     */
    def getThreadNumber(): Node = {
      intrinsic(CJIntrinsicType.GetThreadNumber, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetBlockingCJThreadNumber()`
     * Return the number of blocked Cangjie threads.
     */
    def getBlockingThreadNumber(): Node = {
      intrinsic(CJIntrinsicType.GetBlockingThreadNumber, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetNativeThreadNumber()`
     * Return the number of running scheduler OS threads.
     */
    def getNativeThreadNumber(): Node = {
      intrinsic(CJIntrinsicType.GetNativeThreadNumber, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetMaxHeapSize()`
     * Return the maximum heap capacity in bytes.
     */
    def getMaxHeapSize(): Node = {
      intrinsic(CJIntrinsicType.GetMaxHeapSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetAllocatedHeapSize()`
     * Return the currently allocated heap size in bytes.
     */
    def getAllocateHeapSize(): Node = {
      intrinsic(CJIntrinsicType.GetAllocateHeapSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" ssize_t CJ_MCC_GetRealHeapSize()`
     * Return physical heap memory usage, or a negative error code. std.runtime
     * declares UIntNative and casts back to Int64 to inspect those error codes.
     */
    def getRealHeapSize(): Node = {
      intrinsic(CJIntrinsicType.GetRealHeapSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" size_t CJ_MCC_GetGCCount()`
     * Return the cumulative collection count.
     */
    def getGCCount(): Node = {
      intrinsic(CJIntrinsicType.GetGCCount, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" uint64_t CJ_MCC_GetGCTimeUs()`
     * Return cumulative collection time in microseconds; std.runtime exposes Int64.
     */
    def getGCTimeUs(): Node = {
      intrinsic(CJIntrinsicType.GetGCTimeUs, MethodSignature()(Int64))()
    }

    /** `extern "C" size_t CJ_MCC_GetGCFreedSize()`
     * Return the cumulative number of bytes reclaimed by GC.
     */
    def getGCFreedSize(): Node = {
      intrinsic(CJIntrinsicType.GetGCFreedSize, MethodSignature()(AddrUInt))()
    }

    /** `extern "C" void CJ_MCC_SetGCThreshold(uint64_t threshold)`
     * Set the user-specified reference GC threshold. Use Void, not a Unit sret.
     */
    def setGCThreshold(threshold: Node): Node = {
      intrinsic(CJIntrinsicType.SetGCThreshold, MethodSignature(UInt64)(SignatureType.Void))(threshold)
    }

    /** `extern "C" void CJ_MCC_InvokeGC(bool sync)`
     * Request a collection; heavy=true waits for completion, false requests it
     * asynchronously. The exported entry saves callee-saved registers before
     * calling MCC_InvokeGCImpl. Use Void to avoid a hidden Unit sret.
     */
    def invokeGC(heavy: Node): Node = {
      intrinsic(CJIntrinsicType.InvokeGC, MethodSignature(Boolean)(SignatureType.Void))(heavy)
    }

    /** `extern "C" bool CJ_MCC_DumpCJHeapData(int fd)`
     * Dump the heap to a file descriptor and report success. The runtime
     * duplicates the descriptor, so ownership stays with the caller.
     */
    def dumpCjHeapData(fd: Node): Node = {
      intrinsic(CJIntrinsicType.DumpCjHeapData, MethodSignature(Int32)(Boolean))(fd)
    }

    /** `extern "C" bool MCC_StartCpuProfiling()` (exported as CJ_MCC_StartCpuProfiling).
     * Start sampling and report success; starting an active profiler fails.
     * The alias header says size_t, but the implementation and stdlib use Bool.
     */
    def startCjCPUProfiling(): Node = {
      intrinsic(CJIntrinsicType.StartCjCPUProfiling, MethodSignature()(Boolean))()
    }

    /** `extern "C" bool MCC_StopCpuProfiling(int fd)` (exported as CJ_MCC_StopCpuProfiling).
     * Stop sampling and write the profile to fd, reporting success as Bool.
     */
    def stopCjCPUProfiling(fd: Node): Node = {
      intrinsic(CJIntrinsicType.StopCjCPUProfiling, MethodSignature(Int32)(Boolean))(fd)
    }

    def unapply(call: Call): Option[CJIntrinsicType] = condOpt(call.target) {
      case t: CJIntrinsicTarget => t.target
    }
  }
}

object CHIRIntrinsics {
  enum CJIntrinsicType(val name: String) {
    case AcquireRawData extends CJIntrinsicType("CJ_MCC_AcquireRawData")
    case ReleaseRawData extends CJIntrinsicType("CJ_MCC_ReleaseRawData")
    case ExclusiveScope extends CJIntrinsicType("CJ_MCC_ExclusiveScope")
    case FillInStackTrace extends CJIntrinsicType("CJ_MCC_FillInStackTrace")
    case DecodeStackTrace extends CJIntrinsicType("CJ_MCC_DecodeStackTrace")
    case FutureInit extends CJIntrinsicType("CJ_MCC_FutureInit")
    case FutureIsComplete extends CJIntrinsicType("CJ_MCC_FutureIsComplete")
    case FutureWait extends CJIntrinsicType("CJ_MCC_FutureWait")
    case FutureNotifyAll extends CJIntrinsicType("CJ_MCC_FutureNotifyAll")
    case MutexInit extends CJIntrinsicType("CJ_MCC_MutexInit")
    case MutexLock extends CJIntrinsicType("CJ_MCC_MutexLock")
    case MutexTryLock extends CJIntrinsicType("CJ_MCC_MutexTryLock")
    case MutexCheckStatus extends CJIntrinsicType("CJ_MCC_MutexCheckStatus")
    case MutexUnlock extends CJIntrinsicType("CJ_MCC_MutexUnlock")
    case MonitorInit extends CJIntrinsicType("CJ_MCC_WaitQueueForMonitorInit")
    case WaitQueueInit extends CJIntrinsicType("CJ_MCC_WaitQueueInit")
    case MonitorWait extends CJIntrinsicType("CJ_MCC_MonitorWait")
    case MonitorNotify extends CJIntrinsicType("CJ_MCC_MonitorNotify")
    case MonitorNotifyAll extends CJIntrinsicType("CJ_MCC_MonitorNotifyAll")
    case MultiConditionWait extends CJIntrinsicType("CJ_MCC_MultiConditionMonitorWait")
    case MultiConditionNotify extends CJIntrinsicType("CJ_MCC_MultiConditionMonitorNotify")
    case MultiConditionNotifyAll extends CJIntrinsicType("CJ_MCC_MultiConditionMonitorNotifyAll")
    case Sleep extends CJIntrinsicType("CJ_MRT_Sleep")
    case SetThreadObject extends CJIntrinsicType("CJ_MCC_SetCurrentCJThreadObject")
    case IsThreadObjectInited extends CJIntrinsicType("CJ_MCC_IsThreadObjectInited")
    case GetThreadObject extends CJIntrinsicType("CJ_MCC_GetCurrentCJThreadObject")
    case DumpAllThreadsInfo extends CJIntrinsicType("CJ_MCC_GetAllThreadSnapshot")
    case DumpCurrentThreadInfo extends CJIntrinsicType("CJ_MCC_GetCurrentThreadSnapshot")
    case GetThreadNumber extends CJIntrinsicType("CJ_MCC_GetCJThreadNumber")
    case GetBlockingThreadNumber extends CJIntrinsicType("CJ_MCC_GetBlockingCJThreadNumber")
    case GetNativeThreadNumber extends CJIntrinsicType("CJ_MCC_GetNativeThreadNumber")
    case GetMaxHeapSize extends CJIntrinsicType("CJ_MCC_GetMaxHeapSize")
    case GetAllocateHeapSize extends CJIntrinsicType("CJ_MCC_GetAllocatedHeapSize")
    case GetRealHeapSize extends CJIntrinsicType("CJ_MCC_GetRealHeapSize")
    case GetGCCount extends CJIntrinsicType("CJ_MCC_GetGCCount")
    case GetGCTimeUs extends CJIntrinsicType("CJ_MCC_GetGCTimeUs")
    case GetGCFreedSize extends CJIntrinsicType("CJ_MCC_GetGCFreedSize")
    case SetGCThreshold extends CJIntrinsicType("CJ_MCC_SetGCThreshold")
    case InvokeGC extends CJIntrinsicType("CJ_MCC_InvokeGC")
    case DumpCjHeapData extends CJIntrinsicType("CJ_MCC_DumpCJHeapData")
    case StartCjCPUProfiling extends CJIntrinsicType("CJ_MCC_StartCpuProfiling")
    case StopCjCPUProfiling extends CJIntrinsicType("CJ_MCC_StopCpuProfiling")
  }
}
