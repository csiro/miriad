/*!
 * \file accummode.h
 * \brief The definition of the AccumMode enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TYPES_ACCUMMODE_H
#define ASDMLIB_TYPES_ACCUMMODE_H

/*!
 * \brief The accumulation mode enumeration
 */
typedef enum {
  /*!
   * \brief Fast dump time
   */
  ACCUMMODE_FAST = 0,
  /*!
   * \brief Normal dump time
   */
  ACCUMMODE_NORMAL,
  /*!
   * \brief Not defined or not applicable
   */
  ACCUMMODE_UNDEFINED,
  /*!
   * \brief The count of accumulation modes
   */
  ACCUMMODE_COUNT
} AccumMode;

/*!
 * \brief The string array for the accumulation modes
 */
#define ACCUMMODE_STRINGS                                                      \
  { "FAST", "NORMAL", "UNDEFINED" }


#endif
