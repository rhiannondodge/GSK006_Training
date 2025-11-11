# QueryProjectTemplate

# Index
- [Wiki](#wiki)
- [Issue Request Process](https://github.com/Corrona-IT/QueryProjectTemplate/wiki/Issue-Request-Process)
- [Background and Motivation](#background-and-motivation)
- [How to Use this Template](#how-to-use-this-template)
    - [Setting up the Query Project GitHub Repository](#setting-up-the-query-project-github-repository)
    - [Cloning and Running the Query Project Repository](#cloning-and-running-the-query-project-repository)



# Wiki
[Wiki: QueryProjectTemplate](https://github.com/Corrona-IT/QueryProjectTemplate/wiki)

For more information about this template - check out the GitHub Wiki.


# Background and Motivation
Every client project is made up of data setup and manipulation, model creation, tables, and figures. Code must be written for each data setup and manipulation, each model creation, each table, and each figure.

This template is organized to give guidance on
1) Locations to store scripts for each data setup and manipulation, model creation, table, and figure
2) Locations to pull data from and save project artifacts (datasets, tables, figures, reports) to
3) How to organize and run all the scripts to achieve the desired results

Each Query Project has elements contained in 3 major locations
1) Registry Data Folder - A Sharepoint folder where you read in the registry analytic datasets
2) GitHub - A GitHub repository where the code is stored
3) Query Project Folder - A Sharepoint folder where you save project artifacts (tables, figures, reports, supporting documents)

![query_github_template_map_highest_level drawio](https://github.com/user-attachments/assets/dfcf5234-b836-42dd-a883-6cb1a5a0fdc6)

NOTE: GitHub is intended to be the house for the code that takes (1) the registry analytic dataset and (2) client-, registry-, and query-specific specifications and turns them into datasets, tables, figures, and reports.

GitHub is not intended to house these datasets, tables, figures, or reports. It is simply the code that takes the inputs and creates the outputs.


# How to Use this Template
## Setting up the Query Project GitHub Repository
1) At the start of a new Query project - when you create a new GitHub repository - choose to create the repository from a Template and choose QueryProjectTemplate as the template
   
   ![image](https://github.com/user-attachments/assets/4b1caca9-d035-4212-81cf-4e3759dd5223)
  
2) Make sure the option for "Include all branches" is **unchecked** (otherwise - you will have all development branches included om your new repository)

   ![image](https://github.com/user-attachments/assets/e1376f30-4a2b-4391-b9c0-90ab0811bc01)

3) To be continued...

## Cloning and Running the Query Project Repository
1) Clone the project GitHub repository to your computer
2) Setup your configuration file (config.R)
    1) Create a copy of `config.R.default` and call it `config.R`
  
       ![image](https://github.com/user-attachments/assets/5cc44122-1f77-4120-972a-8d5cc9232798)

       NOTE: `config.R` is in the .gitignore file so it will never get stored on the website. It will live on your computer.
   
    3) Within `config.R` - copy your personal Sharepoint URL to the `registry_data_folder_url` and to the `query_project_folder_url`

       ![image](https://github.com/user-attachments/assets/369d8f0d-8dc6-4861-8e3b-38f06ecfe3d8)

       These links will be stored as these variable names and used to easily and directly read in registry data and store project artifacts to the Query Project Folder
