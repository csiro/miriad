/*!
 * \file correlationmode.h
 * \brief The definition of the CorrelationMode enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-24 Initial revision
 */

#ifndef ASDMLIB_TYPES_CORRELATIONMODE_H
#define ASDMLIB_TYPES_CORRELATIONMODE_H

/*!
 * \brief The CorrelationMode enumeration
 */
typedef enum {
  /*!
   * \brief Cross-correlations only
   */
  CORRELATIONMODE_CROSS_ONLY = 0,
  /*!
   * \brief Auto-correlations only
   */
  CORRELATIONMODE_AUTO_ONLY,
  /*!
   * \brief Auto-correlations and cross-correlations
   */
  CORRELATIONMODE_CROSS_AND_AUTO,
  /*!
   * \brief The count of correlation modes
   */
  CORRELATIONMODE_COUNT
} CorrelationMode;

/*!
 * \brief The string array for the CorrelationMode enumeration
 */
#define CORRELATIONMODE_STRINGS                                                \
  { "CROSS_ONLY", "AUTO_ONLY", "CROSS_AND_AUTO" }

/*!
 * \brief The string array for the CorrelationMode enumeration,
 *        specifically for the binary dataStruct XML
 */
#define CORRELATIONMODE_DATASTRUCT_STRINGS	\
  { "CrossData", "AutoData", "CrossAndAutoData" }

#endif
