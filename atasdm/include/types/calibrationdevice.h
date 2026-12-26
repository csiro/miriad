/*!
 * \file calibrationdevice.h
 * \brief The definition of the CalibrationDevice enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-5 Initial revision
 */

#ifndef ASDMLIB_TYPES_CALIBRATIONDEVICE_H
#define ASDMLIB_TYPES_CALIBRATIONDEVICE_H

/*!
 * \brief The different types of calibration device
 */
typedef enum {
  /*!
   * \brief An absorbing load at the ambient temperature
   */
  CALIBRATIONDEVICE_AMBIENT_LOAD = 0,
  /*!
   * \brief A cool absorbing load
   */
  CALIBRATIONDEVICE_COLD_LOAD,
  /*!
   * \brief A heated absorbing load
   */
  CALIBRATIONDEVICE_HOT_LOAD,
  /*!
   * \brief A noise tube
   */
  CALIBRATIONDEVICE_NOISE_TUBE_LOAD,
  /*!
   * \brief A transparent plate that introduces a 90-degree phase
   *        difference between orthogonal polarizations
   */
  CALIBRATIONDEVICE_QUARTER_WAVE_PLATE,
  /*!
   * \brief An optical attenuator to protect receiver from solar heat
   */
  CALIBRATIONDEVICE_SOLAR_FILTER,
  /*!
   * \brief No device, the receiver looks at the sky
   */
  CALIBRATIONDEVICE_NONE,
  /*!
   * \brief The count of calibration devices
   */
  CALIBRATIONDEVICE_COUNT
} CalibrationDevice;

/*!
 * \brief The string array for the CalibrationType enumeration
 */
#define CALIBRATIONDEVICE_STRINGS                                              \
  {                                                                            \
    "AMBIENT_LOAD", "COLD_LOAD", "HOT_LOAD", "NOISE_TUBE_LOAD",                \
        "QUARTER_WAVE_PLATE", "SOLAR_FILTER", "NONE"                           \
  }

#endif
