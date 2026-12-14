/*!
 * \file scanintent.h
 * \brief The definition of the ScanIntent enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_SCANINTENT_H
#define ASDMLIB_TYPES_SCANINTENT_H

/*!
 * \brief The ScanIntent enumeration
 */
typedef enum {
  /*!
   * \brief Amplitude calibration scan
   */
  SCANINTENT_CALIBRATE_AMPLI = 0,
  /*!
   * \brief Atmosphere calibration scan
   */
  SCANINTENT_CALIBRATE_ATMOSPHERE,
  /*!
   * \brief Bandpass calibration scan
   */
  SCANINTENT_CALIBRATE_BANDPASS,
  /*!
   * \brief Delay calibration scan
   */
  SCANINTENT_CALIBRATE_DELAY,
  /*!
   * \brief Flux measurement scan
   */
  SCANINTENT_CALIBRATE_FLUX,
  /*!
   * \brief Focus calibration scan, Z coordinate to be derived
   */
  SCANINTENT_CALIBRATE_FOCUS,
  /*!
   * \brief Focus calibration scan, X focus coordinate to be derived
   */
  SCANINTENT_CALIBRATE_FOCUS_X,
  /*!
   * \brief Focus calibration scan, Y focus coordinate to be derived
   */
  SCANINTENT_CALIBRATE_FOCUS_Y,
  /*!
   * \brief Phase calibration scan
   */
  SCANINTENT_CALIBRATE_PHASE,
  /*!
   * \brief Pointing calibration scan
   */
  SCANINTENT_CALIBRATE_POINTING,
  /*!
   * \brief Polarization calibration scan
   */
  SCANINTENT_CALIBRATE_POLARIZATION,
  /*!
   * \brief Measure relative gains of sidebands
   */
  SCANINTENT_CALIBRATE_SIDEBAND_RATIO,
  /*!
   * \brief Data from the water vapor radiometers (and correlation data)
   *        are used to derive their calibration parameters
   */
  SCANINTENT_CALIBRATE_WVR,
  /*!
   * \brief Skydip calibration scan
   */
  SCANINTENT_DO_SKYDIP,
  /*!
   * \brief Holography calibration scan
   */
  SCANINTENT_MAP_ANTENNA_SURFACE,
  /*!
   * \brief Data on a celestial calibration sources are used to derive a
   *        map of the primary beam
   */
  SCANINTENT_MAP_PRIMARY_BEAM,
  /*!
   * \brief Target source scan
   */
  SCANINTENT_OBSERVE_TARGET,
  /*!
   * \brief Calibrate the leakage of the feed's polarizations
   */
  SCANINTENT_CALIBRATE_POL_LEAKAGE,
  /*!
   * \brief Calibrate the position angle of the feed
   */
  SCANINTENT_CALIBRATE_POL_ANGLE,
  /*!
   * \brief Used for development
   */
  SCANINTENT_TEST,
  /*!
   * \brief Unspecified scan intent
   */
  SCANINTENT_UNSPECIFIED,
  /*!
   * \brief Determine the position of the antenna
   */
  SCANINTENT_CALIBRATE_ANTENNA_POSITION,
  /*!
   * \brief Determine the phase offset of the antenna
   */
  SCANINTENT_CALIBRATE_ANTENNA_PHASE,
  /*!
   * \brief Do an RFI survey
   */
  SCANINTENT_MEASURE_RFI,
  /*!
   * \brief Determine the pointing model for an antenna
   */
  SCANINTENT_CALIBRATE_ANTENNA_POINTING_MODEL,
  /*!
   * \brief Do a system configuration
   */
  SCANINTENT_SYSTEM_CONFIGURATION,
  /*!
   * \brief Calculate and apply phasing solutions
   */
  SCANINTENT_CALIBRATE_APPPHASE_ACTIVE,
  /*!
   * \brief Apply previously-obtained phasing solutions
   */
  SCANINTENT_CALIBRATE_APPPHASE_PASSIVE,
  /*!
   * \brief Check source scan
   */
  SCANINTENT_OBSERVE_CHECK_SOURCE,
  /*!
   * \brief Enable a gain differential target type
   */
  SCANINTENT_CALIBRATE_DIFFGAIN,
  /*!
   * \brief The count of scan intents
   */
  SCANINTENT_COUNT
} ScanIntent;

/*!
 * \brief The string array for the ScanIntent enumeration
 */
#define SCANINTENT_STRINGS                                                     \
  {                                                                            \
    "CALIBRATE_AMPLI", "CALIBRATE_ATMOSPHERE", "CALIBRATE_BANDPASS",           \
        "CALIBRATE_DELAY", "CALIBRATE_FLUX", "CALIBRATE_FOCUS",                \
        "CALIBRATE_FOCUS_X", "CALIBRATE_FOCUS_Y", "CALIBRATE_PHASE",           \
        "CALIBRATE_POINTING", "CALIBRATE_POLARIZATION",                        \
        "CALIBRATE_SIDEBAND_RATIO", "CALIBRATE_WVR", "DO_SKYDIP",              \
        "MAP_ANTENNA_SURFACE", "MAP_PRIMARY_BEAM", "OBSERVE_TARGET",           \
        "CALIBRATE_POL_LEAKAGE", "CALIBRATE_POL_ANGLE", "TEST", "UNSPECIFIED", \
        "CALIBRATE_ANTENNA_POSITION", "CALIBRATE_ANTENNA_PHASE",               \
        "MEASURE_RFI", "CALIBRATE_ANTENNA_POINTING_MODE",                      \
        "SYSTEM_CONFIGURATION", "CALIBRATE_APPPHASE_ACTIVE",                   \
        "CALIBRATE_APPPHASE_PASSIVE", "OBSERVE_CHECK_SOURCE",                  \
        "CALIBRATE_DIFFGAIN"                                                   \
  }

#endif
