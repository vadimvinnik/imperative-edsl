cmake_minimum_required(VERSION 3.10)
project(ImperativeEdslDemo)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

add_library(ImperativeEdsl INTERFACE)
target_include_directories(ImperativeEdsl INTERFACE ${CMAKE_CURRENT_SOURCE_DIR})

add_executable(demo_fibonacci demo_fibonacci.cpp)
target_link_libraries(demo_fibonacci ImperativeEdsl)

add_executable(demo_fibonacci_list demo_fibonacci_list.cpp)
target_link_libraries(demo_fibonacci_list ImperativeEdsl)

add_executable(demo_sort demo_sort.cpp)
target_link_libraries(demo_sort ImperativeEdsl)