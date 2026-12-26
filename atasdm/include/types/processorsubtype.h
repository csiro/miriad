/*!
 * \file processorsubtype.h
 * \brief The definition of the ProcessorSubType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TYPES_PROCESSORSUBTYPE_H
#define ASDMLIB_TYPES_PROCESSORSUBTYPE_H

/*!
 * \brief The ProcessorType enumeration
 */
typedef enum {
  /*!
   * \brief ALMA correlator
   */
  PROCESSORSUBTYPE_ALMA_CORRELATOR_MODE = 0,
  /*!
   * \brief Square law detector
   */
  PROCESSORSUBTYPE_SQUARE_LAW_DETECTOR,
  /*!
   * \brief Holography
   */
  PROCESSORSUBTYPE_HOLOGRAPHY,
  /*!
   * \brief ALMA radiometer
   */
  PROCESSORSUBTYPE_ALMA_RADIOMETER,
  /*!
   * \brief ATCA correlator
   */
  PROCESSORSUBTYPE_ATCA_CORRELATOR_MODE,
  /*!
   * \brief The count of processor sub types
   */
  PROCESSORSUBTYPE_COUNT
} ProcessorSubType;

/*!
 * \brief The string array for the ProcessorType enumeration
 */
#define PROCESSORSUBTYPE_STRINGS                                               \
  {                                                                            \
    "ALMA_CORRELATOR_MODE", "SQUARE_LAW_DETECTOR", "HOLOGRAPHY",               \
        "ALMA_RADIOMETER", "ATCA_CORRELATOR_MODE"                              \
  }

#endif
