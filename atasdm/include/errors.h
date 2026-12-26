/*!
 * \file errors.h
 * \brief Error code definitions for the (A)SDM library
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2022-Feb-2 Initial revision
 */

#ifndef ASDMLIB_ERRORS_H
#define ASDMLIB_ERRORS_H

#include <libxml/xmlerror.h>

/*!
 * \brief Error codes from the (A)SDM library
 *
 * This should be defined in such a way that we can use an X macro
 * later to define an enumeration and the error strings.
 * The ASDMLIB_GENERIC_ERROR must always be the last in the list.
 */
#define FOR_LIST_OF_ASDMLIB_ERRORS(DO)					\
  DO(0, ASDMLIB_ERROR_NO_ERROR, "No error")				\
  DO(1, ASDMLIB_ERROR_BASE_DIRECTORY_NOT_USABLE,			\
     "The output directory cannot be opened")				\
  DO(2, ASDMLIB_ERROR_BASE_DIRECTORY_NOT_SPECIFIED,			\
     "The output directory was not specified")				\
  DO(3, ASDMLIB_ERROR_BASE_DIRECTORY_TOO_LONG,				\
     "The base output directory is too long")				\
  DO(4, ASDMLIB_ERROR_REQUIRED_STRINGS_NOT_SUPPLIED,			\
     "Required string variables were specified as NULL pointers")	\
  DO(5, ASDMLIB_ERROR_OUTPUT_DIRECTORY_NOT_STRING,			\
     "The output directory is not a string")				\
  DO(6, ASDMLIB_ERROR_OUTPUT_DIRECTORY_INFORMATION_NOT_SUPPLIED,	\
     "The output directory could not be determined as not enough information was supplied") \
  DO(7, ASDMLIB_ERROR_OUTPUT_DIRECTORY_TOO_LONG,			\
     "The output directory is too long")				\
  DO(8, ASDMLIB_ERROR_INVALID_DATASET_FD,				\
     "The dataset file descriptor is invalid")				\
  DO(9, ASDMLIB_ERROR_DATASET_ALREADY_CLOSED,				\
     "The dataset is already closed")					\
  DO(10, ASDMLIB_ERROR_DUPLICATE_RAW_READ_WRITE_REQUEST,		\
     "Unable to open a raw read-write dataset because another dataset already has that permission") \
  DO(11, ASDMLIB_ERROR_EXISTING_ARCHIVAL_ACCESS,			\
     "Unable to open a raw read-write dataset because another dataset has archival access") \
  DO(12, ASDMLIB_ERROR_EXISTING_ARCHIVE,				\
     "Unable to open a raw read-write dataset because an archive dataset already exists") \
  DO(13, ASDMLIB_ERROR_CONFLICTING_RAW_READ_WRITE_REQUEST,		\
     "Unable to open a raw read-only dataset because another dataset already has raw read-write access") \
  DO(14, ASDMLIB_ERROR_RAW_DATA_NOT_AVAILABLE,				\
     "Unable to open a raw read-only dataset because the raw data doesn't exist") \
  DO(15, ASDMLIB_ERROR_READWRITE_ACCESS_NOT_SPECIFIED,			\
     "No code specifying read-write or read-only was specified")	\
  DO(16, ASDMLIB_ERROR_DATATYPE_NOT_SPECIFIED,				\
     "No code specifying which type of data was specified")		\
  DO(17, ASDMLIB_ERROR_DUPLICATE_ARCHIVAL_READ_WRITE_REQUEST,		\
     "Unable to open an archive read-write dataset because another dataset already has that permission") \
  DO(18, ASDMLIB_ERROR_NULL_DATASET_PROVIDED,				\
     "A NULL pointer was supplied while trying to read a dataset")	\
  DO(19, ASDMLIB_ERROR_DATASET_DIRECTORY_NOT_FOUND,			\
     "When asked to read a dataset, couldn't find the directory to read from") \
  DO(20, ASDMLIB_ERROR_DATASET_TABLE_NOT_FOUND,				\
     "The table is not present in the specified location")		\
  DO(21, ASDMLIB_ERROR_DATASET_NOT_WRITEABLE,				\
     "A request was made to write to a dataset that was not opened with write access") \
  DO(22, ASDMLIB_ERROR_TABLE_XMLWRITER_FAILED,				\
     "Couldn't create an XmlWriter for table output")			\
  DO(23, ASDMLIB_ERROR_TABLE_XML_DOCUMENT_OPEN_FAILED,			\
     "Couldn't start an XML document")					\
  DO(24, ASDMLIB_ERROR_TABLE_XML_DOCUMENT_CLOSE_FAILED,			\
     "Couldn't end an XML document")					\
  DO(25, ASDMLIB_ERROR_TABLE_XML_ELEMENT_FAILED,			\
     "Couldn't create an XML element")					\
  DO(26, ASDMLIB_ERROR_DATASET_NOT_OPEN,				\
     "The specified dataset FD is not opened")				\
  DO(27, ASDMLIB_ERROR_COULD_NOT_ADD_STATION,				\
     "Could not add a station to the dataset")				\
  DO(28, ASDMLIB_ERROR_COULD_NOT_ADD_ANTENNA,				\
     "Could not add an antenna to the dataset")				\
  DO(29, ASDMLIB_ERROR_COULD_NOT_ADD_WEATHER,				\
     "Could not add a weather point to the dataset")			\
  DO(30, ASDMLIB_ERROR_COULD_NOT_ADD_SCHEDBLOCK_SUMMARY,		\
     "Could not add a scheduling block summary to the dataset")		\
  DO(31, ASDMLIB_ERROR_COULD_NOT_ADD_EXECUTIONBLOCK,			\
     "Could not add an execution block to the dataset")			\
  DO(32, ASDMLIB_ERROR_INVALID_SCHEDBLOCK_SUMMARY_ID,			\
     "Could not find the specified scheduling block summary ID")	\
  DO(33, ASDMLIB_ERROR_INVALID_STATION_ID,				\
     "Could not find the specified station ID")				\
  DO(34, ASDMLIB_ERROR_INVALID_ANTENNA_ID,				\
     "Could not find the specified antenna ID")				\
  DO(35, ASDMLIB_ERROR_INVALID_EXECUTIONBLOCK_ID,			\
     "Could not find the specified execution block ID")			\
  DO(36, ASDMLIB_ERROR_COULD_NOT_ADD_SPECTRALWINDOW,			\
     "Could not add a spectral window to the dataset")			\
  DO(37, ASDMLIB_ERROR_COULD_NOT_ADD_RECEIVER,				\
     "Could not add a receiver to the dataset")				\
  DO(38, ASDMLIB_ERROR_COULD_NOT_ADD_FEED,				\
     "Could not add a feed to the dataset")				\
  DO(39, ASDMLIB_ERROR_COULD_NOT_ADD_SWITCHCYCLE,			\
     "Could not add a switch cycle to the dataset")			\
  DO(40, ASDMLIB_ERROR_COULD_NOT_ADD_POLARIZATION,			\
     "Could not add a polarization entry to the dataset")		\
  DO(41, ASDMLIB_ERROR_COULD_NOT_ADD_DATADESCRIPTION,			\
     "Could not add a data description entry to the dataset")		\
  DO(42, ASDMLIB_ERROR_COULD_NOT_ADD_CORRELATORMODE,			\
     "Could not add a correlator mode entry to the dataset")		\
  DO(43, ASDMLIB_ERROR_COULD_NOT_ADD_PROCESSOR,				\
     "Could not add a processor entry to the dataset")			\
  DO(44, ASDMLIB_ERROR_COULD_NOT_ADD_CONFIGDESCRIPTION,			\
     "Could not add a configuration description entry to the dataset")	\
  DO(45, ASDMLIB_ERROR_COULD_NOT_ADD_SOURCE,				\
     "Could not add a source entry to the dataset")			\
  DO(46, ASDMLIB_ERROR_COULD_NOT_ADD_FIELD,				\
     "Could not add a field entry to the dataset")			\
  DO(47, ASDMLIB_ERROR_COULD_NOT_ADD_STATE,				\
     "Could not add a state entry to the dataset")			\
  DO(48, ASDMLIB_ERROR_XML_WRITE_FAILED,				\
     "A write attempt by libxml failed")				\
  DO(49, ASDMLIB_ERROR_XML_END_FAILED,					\
     "Could not end the XML document")					\
  DO(50, ASDMLIB_ERROR_XMLWRITER_INVALID,				\
     "Routine was supplied with an invalid xmlWriter pointer")		\
  DO(51, ASDMLIB_ERROR_INFORMATION_MISSING,				\
     "Required information not supplied")				\
  DO(52, ASDMLIB_ERROR_INVALID_NUM_MODES,				\
     "Invalid number of processing modes specified")			\
  DO(53, ASDMLIB_ERROR_COULD_NOT_START_SCAN,				\
     "Could not add a new scan to the dataset")				\
  DO(54, ASDMLIB_ERROR_INVALID_CONFIGDESCRIPTION_ID,			\
     "Could not find the specified configuration description ID")	\
  DO(55, ASDMLIB_ERROR_INVALID_PROCESSOR_ID,				\
     "Could not find the associated processor ID")			\
  DO(56, ASDMLIB_ERROR_CONFIGDESCRIPTION_REQUIRED,			\
     "A scan needs at least one configuration description")		\
  DO(57, ASDMLIB_ERROR_UNEXPECTED_TABLE_LINKAGES,			\
     "The ASDM tables are not linked properly, this is an internal error") \
  DO(58, ASDMLIB_ERROR_UNSUPPORTED_PROCESSORTYPE,			\
     "The specified processor type is currently not supported")		\
  DO(59, ASDMLIB_ERROR_MAGIC_NUMBER_OUT_OF_RANGE,			\
     "Supplied enumeration value is out of range")			\
  DO(60, ASDMLIB_ERROR_UNSUPPORTED_PROCESSORSUBTYPE,			\
     "The specified processor subtype is currently not supported")	\
  DO(61, ASDMLIB_ERROR_INVALID_SCAN_NUMBER,				\
     "The specified scan number is not recognised")			\
  DO(62, ASDMLIB_ERROR_INVALID_SUBSCAN_NUMBER,				\
     "The specified subscan number is not recognised")			\
  DO(63, ASDMLIB_ERROR_INVALID_INTEGRATION_NUMBER,			\
     "The specified integration number is not in this subscan")		\
  DO(64, ASDMLIB_ERROR_INVALID_FIELD_NUMBER,				\
     "The specified field number is not recognised")			\
  DO(65, ASDMLIB_ERROR_SCAN_SUBSCAN_ANTENNA_MISMATCH,			\
     "The number of antennas in the subscan does not match the scan")	\
  DO(66, ASDMLIB_ERROR_INVALID_ANTENNA_STATE,				\
     "A specified antenna state is not recognised")			\
  DO(67, ASDMLIB_ERROR_BLOB_COULD_NOT_BE_OPENED,			\
     "BLOB could not be opened")					\
  DO(68, ASDMLIB_ERROR_BLOB_WRITE_FAIL,					\
     "A write to the BLOB did not succeed")				\
  DO(69, ASDMLIB_ERROR_UNALLOCATED_DATA_TARGET, "Data target is NULL")		\
  DO(70, ASDMLIB_ERROR_BLOB_READ_FAIL,					\
     "A read from the BLOB did not succeed (truncated or I/O error)")	\
  DO(71, ASDMLIB_GENERIC_ERROR, "Something bad happened")

/*!
 * \brief Our X macro to create enumeration definitions
 */
#define DEFINE_ENUMERATION(num, name, string) name = num,

typedef enum {
	      FOR_LIST_OF_ASDMLIB_ERRORS(DEFINE_ENUMERATION)
} asdmlib_errorcode;

/*!
 * \brief Our X macro to create a string array
 */
#define DEFINE_STRING_ARRAY(num, name, string) string,

/*!
 * \brief The structure for our error handling
 */
typedef struct {
  /*!
   * \brief The error code
   */
  asdmlib_errorcode errorcode;
  /*!
   * \brief The filename where the error occurred
   */
  char *error_sourcefile;
  /*!
   * \brief The line number where the error occurred
   */
  int error_linenumber;
  /*!
   * \brief The XML error structure, if this is an XML error
   */
  xmlErrorPtr error_xml;
} asdmlib_err;

/*!
 * \brief A helper macro to set an error structure quickly
 */
#define ASDMLIB_SETERROR(e, c) do {					\
    if (e != NULL) { e->errorcode = c; e->error_sourcefile = __FILE__; e->error_linenumber = __LINE__; } \
  } while (0)

/*!
 * \brief A quick check macro to exit a routine if the error is
 *        already set
 */
#define IF_ASDMLIB_CHECK_ERROR_SET(e) if ((e != NULL) && (e->errorcode != ASDMLIB_ERROR_NO_ERROR)) return

/*!
 * \brief A helper macro to set an XML error in this library
 */
#define IF_ASDMLIB_XML_ERROR(e, rc, c) do {		\
    if ((e != NULL) && (rc < 0)) { ASDMLIB_SETERROR(e, c); xmlCopyError(xmlGetLastError(), e->error_xml); } \
  } while (0)

/*!
 * \brief The string array for the error codes
 */
#define ASDMLIB_ERRORS_STRINGS { FOR_LIST_OF_ASDMLIB_ERRORS(DEFINE_STRING_ARRAY) }

// Routine definitions.
void asdm_init_error(asdmlib_err* error);
const char *asdm_error_string(asdmlib_err *error);

#endif
