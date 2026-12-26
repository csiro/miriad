/*!
 * \file asdm_array_output_type.h
 * \brief The definition of the asdm_array_output_type_t enumeration
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_ASDM_ARRAY_OUTPUT_TYPE_H
#define ASDMLIB_TYPES_ASDM_ARRAY_OUTPUT_TYPE_H

/*!
 * \brief The type of output to make from an array
 */
typedef enum asdm_array_output_type_e {
  /*!
   * \brief Make a direct string output
   */
  ASDM_ARRAY_OUTPUT_STRING = 0,
  /*!
   * \brief Make a string output from an array of possible strings
   */
  ASDM_ARRAY_OUTPUT_STRINGARRAY,
  /*!
   * \brief Make a direct integer output
   */
  ASDM_ARRAY_OUTPUT_INTEGER,
  /*!
   * \brief Make a direct floating-point output
   */
  ASDM_ARRAY_OUTPUT_FLOAT,
  /*!
   * \brief Make a complex number output (assumed to be floating point)
   */
  ASDM_ARRAY_OUTPUT_COMPLEX,
  /*!
   * \brief Make an output of multiple Intervals
   */
  ASDM_ARRAY_OUTPUT_INTERVAL,
  /*!
   * \brief Make a boolean output
   */
  ASDM_ARRAY_OUTPUT_BOOLEAN,
  /*!
   * \brief Make a string output from an Antenna tag
   */
  ASDM_ARRAY_OUTPUT_TAG_ANTENNA,
  /*!
   * \brief Make a string output from a ConfigDescription tag
   */
  ASDM_ARRAY_OUTPUT_TAG_CONFIGDESCRIPTION,
  /*!
   * \brief Make a string output from a SwitchCycle tag
   */
  ASDM_ARRAY_OUTPUT_TAG_SWITCHCYCLE,
  /*!
   * \brief Make a string output from a DataDescription tag
   */
  ASDM_ARRAY_OUTPUT_TAG_DATADESCRIPTION,
  /*!
   * \brief Make a string output from a State tag
   */
  ASDM_ARRAY_OUTPUT_TAG_STATE,
  /*!
   * \brief Make a string output from a SpectralWindow tag
   */
  ASDM_ARRAY_OUTPUT_TAG_SPECTRALWINDOW,
} asdm_array_output_type_t;


#endif
