package scala.scalanative.runtime

import scala.scalanative.unsafe.CVoidPtr
import scala.scalanative.unsafe.extern

@extern
object py {
  def Py_IncRef(
      obj: CVoidPtr
  ): Unit = extern

  def Py_DecRef(
      obj: CVoidPtr
  ): Unit = extern

  def Py_XIncRef(
      obj: CVoidPtr
  ): Unit = extern

  def Py_XDecRef(
      obj: CVoidPtr
  ): Unit = extern

  def Py_XIncRefPrint(
      obj: CVoidPtr,
      message: String
  ): Unit = extern

  def Py_XDecRefPrint(
      obj: CVoidPtr,
      message: String
  ): Unit = extern

  def DebugPrint(
      message: String
  ): Unit = extern

  def DebugPrintPointer(
      obj: CVoidPtr
  ): Unit = extern

  def DebugPrintValue(
      obj: CVoidPtr
  ): Unit = extern
}
