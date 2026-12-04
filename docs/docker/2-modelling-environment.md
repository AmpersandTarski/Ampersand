---
description: >-
  Deploying your Ampersand-script involves building an application, baking an
  image,  deploying it on your local docker platform, and running the result
  from your browser. Most of that process is automa
---

# Deploy your own web application on your laptop

The compiler generates the Docker files for your web application with the command `ampersand deploy`:
a compose file with the application and its MariaDB database, a Dockerfile that builds the application from your script, and a script that installs the database.
[Deploying your prototype](../guides/deploying-your-prototype.md) takes you from an empty folder to a running application in four steps, and lists what can go wrong.
