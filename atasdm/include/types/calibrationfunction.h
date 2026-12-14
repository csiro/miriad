/*!
 * \file calibrationfunction.h
 * \brief The definition of the CalibrationFunction enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-26 Initial revision
 */

#ifndef ASDMLIB_TYPES_CALIBRATIONFUNCTION_H
#define ASDMLIB_TYPES_CALIBRATIONFUNCTION_H

/*!
 * \brief The CalibrationFunction enumeration
 */
typedef enum {
  /*!
   * \brief The scan is the first in a calibration set
   */
  CALIBRATIONFUNCTION_FIRST = 0,
  /*!
   * \brief The scan is the last in a calibration set
   */
  CALIBRATIONFUNCTION_LAST,
  /*!
   * \brief The function is not specified
   */
  CALIBRATIONFUNCTION_UNSPECIFIED,
  /*!
   * \brief The count of calibration functions
   */
  CALIBRATIONFUNCTION_COUNT
} CalibrationFunction;

/*!
 * \brief The string array for the CalibrationFunction enumeration
 */
#define CALIBRATIONFUNCTION_STRINGS                                            \
  { "FIRST", "LAST", "UNSPECIFIED" }

#endif
