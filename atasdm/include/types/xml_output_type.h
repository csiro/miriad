/*!
 * \file xml_output_type.h
 * \brief The definition of the xml_output_type_t enumeration
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_XML_OUTPUT_TYPE_H
#define ASDMLIB_TYPES_XML_OUTPUT_TYPE_H

/*!
 * \brief An enumeration describing what type of XML output a routine
 *        should make
 */
typedef enum xml_output_type_e {
  /*!
   * \brief Write the full output
   */
  XML_OUTPUT_TYPE_FULL = 1,
  /*!
   * \brief Write a summary output as an Entity
   */
  XML_OUTPUT_TYPE_SUMMARY_ENTITY,
  /*!
   * \brief Write a summary output as a ContainerEntity
   */
  XML_OUTPUT_TYPE_SUMMARY_CONTAINERENTITY,
  /*!
   * \brief Write a summary output for the ASDM file
   */
  XML_OUTPUT_TYPE_SUMMARY_TABLE,
} xml_output_type_t;



#endif
