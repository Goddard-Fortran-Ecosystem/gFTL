# Copies of derived types that hold containers, made by compiler paths
# that may skip the containers' defined assignment, plus tests of the
# Set/Map tree that those copies rely on.  The .pf files are listed
# relative to this directory so that pFUnit writes the generated
# sources into the build tree.

add_pfunit_ctest (test_container_copy.x
  TEST_SOURCES Test_ContainerCopy.pf Test_TreeStress.pf Test_TreeIterators.pf
  OTHER_SOURCES CopyContainers.F90
  LINK_LIBRARIES gftl-v2
  )
add_dependencies (tests test_container_copy.x)

add_pfunit_ctest (test_ordered_map_copy.x
  TEST_SOURCES Test_OrderedMapCopy.pf
  OTHER_SOURCES OrderedMapContainers.F90
  LINK_LIBRARIES gftl-v2
  )
add_dependencies (tests test_ordered_map_copy.x)

add_pfunit_ctest (test_deque_copy.x
  TEST_SOURCES Test_DequeCopy.pf
  OTHER_SOURCES DequeContainers.F90
  LINK_LIBRARIES gftl-v2
  )
add_dependencies (tests test_deque_copy.x)
