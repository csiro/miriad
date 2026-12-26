/*!
 * \file correlationbit.h
 * \brief The definition of the CorrelationBit enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_CORRELATIONBIT_H
#define ASDMLIB_TYPES_CORRELATIONBIT_H

/*!
 * \brief The correlation bit depth enumeration
 */
typedef enum {
  /*!
   * \brief Two bit correlation
   */
  CORRELATIONBIT_BITS_2X2 = 0,
  /*!
   * \brief Three bit correlation
   */
  CORRELATIONBIT_BITS_3X3,
  /*!
   * \brief Four bit correlation
   */
  CORRELATIONBIT_BITS_4X4,
  /*!
   * \brief Eight bit correlation (BIGCAT addition)
   */
  CORRELATIONBIT_BITS_8X8,
  /*!
   * \brief Sixteen bit correlation (BIGCAT addition)
   */
  CORRELATIONBIT_BITS_16X16,
  /*!
   * \brief The count of sideband processing modes
   */
  CORRELATIONBIT_COUNT
} CorrelationBit;

/*!
 * \brief The string array for the correlation bit depth
 */
#define CORRELATIONBIT_STRINGS                                                 \
  { "BITS_2X2", "BITS_3X3", "BITS_4X4", "BITS_8X8", "BITS_16X16" }

#endif
