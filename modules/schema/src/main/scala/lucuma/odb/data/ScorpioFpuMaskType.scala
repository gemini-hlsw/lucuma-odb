// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.odb.data

import cats.syntax.either.*
import lucuma.core.enums.ScorpioFpu
import lucuma.core.model.sequence.scorpio.ScorpioFpuMask
import lucuma.core.util.Enumerated

/** Which kind of `ScorpioFpuMask` a step uses. */
enum ScorpioFpuMaskType(val tag: String) derives Enumerated:
  case Imaging   extends ScorpioFpuMaskType("imaging")
  case LongSlit  extends ScorpioFpuMaskType("long_slit")
  case ColdBlock extends ScorpioFpuMaskType("cold_block")

object ScorpioFpuMaskType:

  def of(mask: ScorpioFpuMask): ScorpioFpuMaskType =
    mask match
      case ScorpioFpuMask.Imaging     => Imaging
      case ScorpioFpuMask.LongSlit(_) => LongSlit
      case ScorpioFpuMask.ColdBlock   => ColdBlock

  /** The mask of this type, where the slit is present only for a long slit. */
  def toMask(maskType: ScorpioFpuMaskType, slit: Option[ScorpioFpu]): Either[String, ScorpioFpuMask] =
    (maskType, slit) match
      case (Imaging, None)     => ScorpioFpuMask.Imaging.asRight
      case (LongSlit, Some(f)) => ScorpioFpuMask.LongSlit(f).asRight
      case (ColdBlock, None)   => ScorpioFpuMask.ColdBlock.asRight
      case _                   => s"Inconsistent SCORPIO focal plane mask: ${maskType.tag}, slit $slit".asLeft
