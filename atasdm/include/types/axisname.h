/*!
 * \file axisname.h
 * \brief The definition of the AxisName enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TYPES_AXISNAME_H
#define ASDMLIB_TYPES_AXISNAME_H

/*!
 * \brief The axis name enumeration
 */
typedef enum {
  /*!
   * \brief The time axis [0]
   */
  AXISNAME_TIM = 0,
  /*!
   * \brief The baseline axis [1]
   */
  AXISNAME_BAL,
  /*!
   * \brief The antenna axis [2]
   */
  AXISNAME_ANT,
  /*!
   * \brief A combined antenna or baseline axis [3]
   */
  AXISNAME_BALANT,
  /*!
   * \brief The baseband axis [4]
   */
  AXISNAME_BAB,
  /*!
   * \brief The spectral window axis [5]
   */
  AXISNAME_SPW,
  /*!
   * \brief The sideband axis [6]
   */
  AXISNAME_SIB,
  /*!
   * \brief The subband axis [7]
   */
  AXISNAME_SUB,
  /*!
   * \brief The bin axis [8]
   */
  AXISNAME_BIN,
  /*!
   * \brief The atmospheric phase correction axis [9]
   */
  AXISNAME_APC,
  /*!
   * \brief The spectral point axis [10]
   */
  AXISNAME_SPP,
  /*!
   * \brief The polarization axis (Stokes parameters) [11]
   */
  AXISNAME_POL,
  /*!
   * \brief The Stokes parameter axis [12]
   */
  AXISNAME_STO,
  /*!
   * \brief The holography axis
   */
  AXISNAME_HOL,
  /*!
   * \brief The count of axis names
   */
  AXISNAME_COUNT
} AxisName;

/*!
 * \brief The string array for the axis names, as shown in XML tables
 */
#define AXISNAME_STRINGS                                                       \
  {                                                                            \
    "TIM", "BAL", "ANT", "BAL+ANT", "BAB", "SPW", "SIB", "SUB", "BIN", "APC",  \
        "SPP", "POL", "STO", "HOL"                                             \
  }

/*!
 * \brief The string array for the axis names, as shown in BLOB XML headers
 */
#define AXISNAME_STRINGS_BLOB						\
  {									\
    "TIM", "BAL", "ANT", "BAL ANT", "BAB", "SPW", "SIB", "SUB", "BIN", "APC", \
      "SPP", "POL", "STO", "HOL"					\
  }


#endif
