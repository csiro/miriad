/*!
 * \file caldataorigin.h
 * \brief The definition of the CalDataOrigin enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_CALDATAORIGIN_H
#define ASDMLIB_TYPES_CALDATAORIGIN_H

/*!
 * \brief The CalDataOrigin enumeration
 */
typedef enum {
  /*!
   * \brief Calibration data came from the total power unit
   */
  CALDATAORIGIN_TOTAL_POWER = 0,
  /*!
   * \brief Calibration data came from the WVR
   */
  CALDATAORIGIN_WVR,
  /*!
   * \brief Calibration data came from the channel-averaged autocorrelations
   */
  CALDATAORIGIN_CHANNEL_AVERAGE_AUTO,
  /*!
   * \brief Calibration data came from the channel-averaged cross-correlations
   */
  CALDATAORIGIN_CHANNEL_AVERAGE_CROSS,
  /*!
   * \brief Calibration data came from the full-resolution autocorrelations
   */
  CALDATAORIGIN_FULL_RESOLUTION_AUTO,
  /*!
   * \brief Calibration data came from the full-resolution cross-correlations
   */
  CALDATAORIGIN_FULL_RESOLUTION_CROSS,
  /*!
   * \brief Calibration data came from optical pointing
   */
  CALDATAORIGIN_OPTICAL_POINTING,
  /*!
   * \brief Calibration data came from holography
   */
  CALDATAORIGIN_HOLOGRAPHY,
  /*!
   * \brief There is no calibration data
   */
  CALDATAORIGIN_NONE,
  /*!
   * \brief The count of calibration data origins
   */
  CALDATAORIGIN_COUNT
} CalDataOrigin;

/*!
 * \brief The string array for the CalDataOrigin enumeration
 */
#define CALDATAORIGIN_STRINGS                                                  \
  {                                                                            \
    "TOTAL_POWER", "WVR", "CHANNEL_AVERAGE_AUTO", "CHANNEL_AVERAGE_CROSS",     \
        "FULL_RESOLUTION_AUTO", "FULL_RESOLUTION_CROSS", "OPTICAL_POINTING",   \
        "HOLOGRAPHY", "NONE"                                                   \
  }

#endif
