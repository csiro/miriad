/*!
 * \file filtermode.h
 * \brief The definition of the FilterMode enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TYPES_FILTERMODE_H
#define ASDMLIB_TYPES_FILTERMODE_H

/*!
 * \brief The filter mode enumeration
 */
typedef enum {
  /*!
   * \brief Not applicable
   */
  FILTERMODE_NA = 0,
  /*!
   * \brief Time division mode
   */
  FILTERMODE_TDM,
  /*!
   * \brief Tunable filter bank is implemented and used
   */
  FILTERMODE_TFB,
  /*!
   * \brief Not defined
   */
  FILTERMODE_UNDEFINED,
  /*!
   * \brief The count of filter modes
   */
  FILTERMODE_COUNT
} FilterMode;

/*!
 * \brief The string array for the filter modes
 */
#define FILTERMODE_STRINGS                                                     \
  { "FILTER_NA", "TDM", "TFB", "UNDEFINED" }


#endif
