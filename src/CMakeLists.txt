add_executable(sclang-format sclang-format.cpp)

target_link_libraries(sclang-format sprklr)

if(EMSCRIPTEN)
    # One self-contained sclang-format.js (the wasm embedded), exporting a factory:
    #   const mod = await require('./sclang-format.js')();  mod.format(text, 4, false)
    # for Node (VS Code desktop) and web workers (vscode.dev).
    target_link_options(sclang-format PRIVATE
        -lembind
        -sMODULARIZE=1
        -sEXPORT_NAME=createSclangFormat
        -sSINGLE_FILE=1
        -sALLOW_MEMORY_GROWTH=1
        -sENVIRONMENT=node,web,worker
    )
endif()
