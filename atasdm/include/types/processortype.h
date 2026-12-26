/*!
 * \file processortype.h
 * \brief The definition of the ProcessorType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TYPES_PROCESSORTYPE_H
#define ASDMLIB_TYPES_PROCESSORTYPE_H

/*!
 * \brief The ProcessorType enumeration
 */
typedef enum {
  /*!
   * \brief A digital correlator
   */
  PROCESSORTYPE_CORRELATOR = 0,
  /*!
   * \brief A radiometer
   */
  PROCESSORTYPE_RADIOMETER,
  /*!
   * \brief An analogue multi-channel spectrometer
   */
  PROCESSORTYPE_SPECTROMETER,
  /*!
   * \brief The count of processor types
   */
  PROCESSORTYPE_COUNT
} ProcessorType;

/*!
 * \brief The string array for the ProcessorType enumeration
 */
#define PROCESSORTYPE_STRINGS                                                  \
  { "CORRELATOR", "RADIOMETER", "SPECTROMETER" }


#endif
