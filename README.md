# LIST Localities Profiles

<!-- ALL-CONTRIBUTORS-BADGE:START - Do not remove or modify this section -->
[![All Contributors](https://img.shields.io/badge/all_contributors-10-orange.svg?style=flat-square)](#contributors-)
<!-- ALL-CONTRIBUTORS-BADGE:END -->

This is the code used to produce the Locality Profiles.

### Directories

- The code for Locality Profiles can be found on GitHub at [Public-Health-Scotland/list-localities-profiles](https://github.com/Public-Health-Scotland/list-localities-profiles). The latest version, which is mostly tested, will be on the `main` branch. The specific code used in each release can be found by checking the releases section.

- The code for HSCP Profiles is available in the forked repository [Public-Health-Scotland/list-hscp-profiles](https://github.com/Public-Health-Scotland/list-hscp-profiles). This repository is maintained as a fork, allowing any relevant changes made to the Locality Profiles to be synchronised.

- Code for 'custom profiles', which are defined at boundaries other than Locality, is currently maintained on branches within the [Locality Profiles repo](https://github.com/Public-Health-Scotland/list-localities-profiles). A few draft Pull Requests are kept open to facilitate easy reference.

- Both input and output data can be located on the stats drive at: `\\stats\LIST_analytics\West Hub\02 - Scaled Up Work\RMarkdown\Locality Profiles\`

  - Each chapter has its folder used to save input data before a release. The folders include: `Demographics`, `General Health`, `Households`, `Lifestyle & Risk Factors`, `Services`, and `Unscheduled Care`.

  - The `Master RMarkdown Document & Render Code\Output` folder is designated for saving all outputs.

  - The `Final Profiles` folder (and its subdirectories) is used to store completed profiles and related files that are ready for access by LIST colleagues.

### Repository structure

Run the scripts from the root of the repository.

- **`build_profiles.R`**: Select HSCPs and set `create_sdc` and `create_data_workbook`. Word files go to the shared `Profiles Output` folder, with optional Excel workbooks in its `SDC` and `background data` subdirectories. These require `openxlsx2` and `openxlsx`, respectively.
- **`create_testing_chapter.R`**: Render selected chapters for a locality during development. Select the chapter filenames from `bookdown_rmd_files/`.
- **`helper_scripts/global_script.R`**: Loads packages and defines shared functions, including `build_profiles()` and optional workbook generation.
- **`helper_scripts/tables_for_appendix.R`**: Creates the appendix tables. The directory also contains maintenance scripts.
- **`chapter_data_scripts/`**: Chapter-specific analytical scripts, organised into `demographics/`, `households/`, `lifestyle_and_risk_factors/`, `population_health/`, `services/` and `unscheduled_care/`. Numbered scripts retain their execution order.
- **`bookdown_rmd_files/`**: RMarkdown chapters and bookdown configuration. The chapter order is defined in `_bookdown.yaml`; the Word output settings are in `_output.yaml`.
- **`final_copying/`**: Manual publication scripts for reviewed outputs.

Repository paths use lowercase snake_case; R and RMarkdown extensions retain their conventional capitalisation. The names of folders and files on the Stats drive have not changed. Publication-script changes to support the new workbook output directories are tracked separately.

## Contributors ✨

Thanks goes to these wonderful people ([emoji key](https://allcontributors.org/docs/en/emoji-key)):

<!-- ALL-CONTRIBUTORS-LIST:START - Do not remove or modify this section -->
<!-- prettier-ignore-start -->
<!-- markdownlint-disable -->
<table>
  <tbody>
    <tr>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/Andrew-Saul"><img src="https://avatars.githubusercontent.com/u/94113765?v=4?s=100" width="100px;" alt="Andrew-Saul"/><br /><sub><b>Andrew-Saul</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/issues?q=author%3AAndrew-Saul" title="Bug reports">🐛</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/CliveWG"><img src="https://avatars.githubusercontent.com/u/109799428?v=4?s=100" width="100px;" alt="Clive Greatorex"/><br /><sub><b>Clive Greatorex</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/commits?author=CliveWG" title="Code">💻</a> <a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3ACliveWG" title="Reviewed Pull Requests">👀</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/cfraser2020"><img src="https://avatars.githubusercontent.com/u/72806160?v=4?s=100" width="100px;" alt="Craig Fraser "/><br /><sub><b>Craig Fraser </b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/commits?author=cfraser2020" title="Code">💻</a> <a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3Acfraser2020" title="Reviewed Pull Requests">👀</a> <a href="#projectManagement-cfraser2020" title="Project Management">📆</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://publichealthscotland.scot/"><img src="https://avatars.githubusercontent.com/u/5982260?v=4?s=100" width="100px;" alt="James McMahon"/><br /><sub><b>James McMahon</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/commits?author=Moohan" title="Code">💻</a> <a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3AMoohan" title="Reviewed Pull Requests">👀</a> <a href="#projectManagement-Moohan" title="Project Management">📆</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/JosieSteele"><img src="https://avatars.githubusercontent.com/u/166606214?v=4?s=100" width="100px;" alt="Josie Steele"/><br /><sub><b>Josie Steele</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/commits?author=JosieSteele" title="Code">💻</a> <a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3AJosieSteele" title="Reviewed Pull Requests">👀</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/kenneo03git"><img src="https://avatars.githubusercontent.com/u/153850030?v=4?s=100" width="100px;" alt="Kennedy Owusu-Afriyie"/><br /><sub><b>Kennedy Owusu-Afriyie</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3Akenneo03git" title="Reviewed Pull Requests">👀</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/khansh01"><img src="https://avatars.githubusercontent.com/u/114073136?v=4?s=100" width="100px;" alt="Khansa Hussain"/><br /><sub><b>Khansa Hussain</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/commits?author=khansh01" title="Code">💻</a> <a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3Akhansh01" title="Reviewed Pull Requests">👀</a></td>
    </tr>
    <tr>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/RyanDuffy01"><img src="https://avatars.githubusercontent.com/u/82060940?v=4?s=100" width="100px;" alt="RyanDuffy01"/><br /><sub><b>RyanDuffy01</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/commits?author=RyanDuffy01" title="Code">💻</a> <a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3ARyanDuffy01" title="Reviewed Pull Requests">👀</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/There717"><img src="https://avatars.githubusercontent.com/u/79308287?v=4?s=100" width="100px;" alt="Theresa Campbell"/><br /><sub><b>Theresa Campbell</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/commits?author=There717" title="Code">💻</a> <a href="https://github.com/Public-Health-Scotland/list-localities-profiles/pulls?q=is%3Apr+reviewed-by%3AThere717" title="Reviewed Pull Requests">👀</a></td>
      <td align="center" valign="top" width="14.28%"><a href="https://github.com/robbiemac01"><img src="https://avatars.githubusercontent.com/u/109292606?v=4?s=100" width="100px;" alt="robbiemac01"/><br /><sub><b>robbiemac01</b></sub></a><br /><a href="https://github.com/Public-Health-Scotland/list-localities-profiles/issues?q=author%3Arobbiemac01" title="Bug reports">🐛</a></td>
    </tr>
  </tbody>
</table>

<!-- markdownlint-restore -->
<!-- prettier-ignore-end -->

<!-- ALL-CONTRIBUTORS-LIST:END -->

This project follows the [all-contributors](https://github.com/all-contributors/all-contributors) specification. Contributions of any kind welcome!
