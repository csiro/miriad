/*!
 * \file frequencyreferencecode.h
 * \brief The definition of the FrequencyReferenceCode enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_FREQUENCYREFERENCECODE_H
#define ASDMLIB_TYPES_FREQUENCYREFERENCECODE_H

/*!
 * \brief The frequency reference code enumeration
 */
typedef enum {
  /*!
   * \brief Spectral line rest frequency
   */
  FREQUENCYREFERENCECODE_LABREST = 0,
  /*!
   * \brief Dynamic local standard of rest
   */
  FREQUENCYREFERENCECODE_LSRD,
  /*!
   * \brief Kinematic local standard of rest
   */
  FREQUENCYREFERENCECODE_LSRK,
  /*!
   * \brief Barycentric frequency
   */
  FREQUENCYREFERENCECODE_BARY,
  /*!
   * \brief Spectral line frequency
   */
  FREQUENCYREFERENCECODE_REST,
  /*!
   * \brief Geocentric frequency
   */
  FREQUENCYREFERENCECODE_GEO,
  /*!
   * \brief Galactocentric frequency
   */
  FREQUENCYREFERENCECODE_GALACTO,
  /*!
   * \brief Topocentric frequency
   */
  FREQUENCYREFERENCECODE_TOPO,
  /*!
   * \brief The count of sideband processing modes
   */
  FREQUENCYREFERENCECODE_COUNT
} FrequencyReferenceCode;

/*!
 * \brief The string array for the frequency reference codes
 */
#define FREQUENCYREFERENCECODE_STRINGS                                         \
  { "LABREST", "LSRD", "LSRK", "BARY", "REST", "GEO", "GALACTO", "TOPO" }


#endif
