add_project_arguments('-fcheck=all', language : 'fortran')

common_sources = files(
  'tools.f95',
  'init.f95',
  'output.f95'
)

program_sources = files(
  'main.f95'
)

test_sources = [

]


executable('programm', common_sources + program_sources)

foreach t : test_sources
  exe = executable(t[0], files(t[1]) + common_sources)
  test(t[0], exe)
endforeach
