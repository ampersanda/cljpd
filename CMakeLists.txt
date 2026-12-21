# Builds the C code that cljpd made. `bb sim` and `bb device` copy this file next to
# program.c and the Source folder of the game, which is where the SDK looks.
cmake_minimum_required(VERSION 3.14)
set(CMAKE_C_STANDARD 11)
set(SDK $ENV{PLAYDATE_SDK_PATH})
set(PLAYDATE_GAME_NAME ${GAME})
set(PLAYDATE_GAME_DEVICE ${GAME}_DEVICE)
project(${GAME} C ASM)

include_directories(${CLJPD}/runtime ${CLJPD}/vendor/pdui/src/pdui)
file(GLOB SOURCES CONFIGURE_DEPENDS ${CLJPD}/vendor/pdui/src/pdui/*.c ${CLJPD}/runtime/*.c)
list(APPEND SOURCES program.c)

if (TOOLCHAIN STREQUAL "armgcc")
	add_executable(${PLAYDATE_GAME_DEVICE} ${SOURCES})
else()
	add_library(${PLAYDATE_GAME_NAME} SHARED ${SOURCES})
endif()

include(${SDK}/C_API/buildsupport/playdate_game.cmake)
