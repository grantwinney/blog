---
title: Abandoning folders in Obsidian for MOCs, tags, bases, and search
slug: abandoning-folders-in-obsidian
summary: I've always organized my notes like I'm using a file cabinet, but a change in mindset has me abandoning folders for much better options.
featureImageAttr: Photo by <a href="https://unsplash.com/@steve_j?utm_source=unsplash&utm_medium=referral&utm_content=creditCopyText">Steve A Johnson</a> on <a href="https://unsplash.com/photos/white-paper-on-brown-wooden-table-lPX6-ee-1zU?utm_source=unsplash&utm_medium=referral&utm_content=creditCopyText">Unsplash</a>
draft: false
date: 2026-12-05T10:02:00
lastmod:
categories:
topics:
  - Obsidian
series:
series_order:
aliases:
showRelatedContent: true
---
I've used a lot of note-taking apps over the years, including [OneNote](https://onenote.cloud.microsoft/en-us/), [Evernote](https://evernote.com/), [Joplin](https://joplinapp.org/), [Confluence](https://www.atlassian.com/software/confluence), [Obsidian](https://obsidian.md), and others I'm probably forgetting *(should've noted them somewhere)*. And with every single one, I did the same thing without even thinking about it. I kept organizing everything like a friggin' file cabinet.

First, the top folders like "home", "work", "family", "hobbies", "gardening", blah blah blah. And then subfolders under those (rinse and repeat), and eventually some notes buried at the bottom. Then instead of searching for the note I wanted, I'd drill down through the nested folders until I found it. Sometimes I'd forget I moved something and have to check a few folders; other times I'd discover nearly identical notes in several places, which meant combining them into one and deciding which folder it should live in.

It's not surprising, really. Organizing in the physical world has always involved placing things in exactly one place - a file cabinet, card catalog, mail box, shelf, etc. I can't store a tool both in my basement *and* out in the garage, or a book on my bedroom bookshelf *and* on my office shelf. It's only natural that reality carried over to how we use computers, but we can usually do a lot better than this:

```
work
  health benefits
    2024
      medical.md
      dental.md
      vision.md
    2025
      medical.md
      dental.md
      vision.md
```

I didn't even realize it was bothering me until I read a couple articles about [MOCs](https://obsidian.rocks/maps-of-content-effortless-organization-for-notes) (never heard of them before) and [reducing folder usage](https://obsidian.rocks/how-i-use-folders-in-obsidian/) (gave me anxiety just thinking about it), and although it took me a few days to commit to it, I definitely prefer it now. The idea is to stop filing notes under a single category (folder), and make use of other ways to organize and retrieve them. Powerful features in Obsidian like [tags](https://obsidian.md/help/tags), [bases](https://obsidian.md/help/bases), and [search](https://obsidian.md/help/plugins/search) make this possible... and even better, practical.

## Replacing folders with MOCs, tags, and bases

Converting things over wasn't difficult, just a bit of an effort. I started at the bottom of a random folder like the one above, tagging each of the notes in there with things like `health-benefits`, `2024-benefits`, `vision`, `dental`, etc. Then I created a new note to act as a MOC for 2024 benefits, inserting a new base with a view that used the new tags to display all the 2024 notes, which will automatically pull in any note I create in the future with the right tags. That's an important piece of making this work.

After that, I attached a few documents that didn't belong to any *one* type of benefit to the MOC, added links to some health providers, etc - basically, anything that pertained to 2024 health benefits as a whole. Finally, I tagged the MOC too, with something like `annual-benefits-overview`. Then came the tough part... I created a top-level "Notes" folder, dumped all the notes I'd just touched into it, and deleted the subfolder.

After moving through all the benefits notes, with a MOC for each year, I moved up a level and created a MOC for *all* benefits. A new base that lists all notes tagged with `annual-benefits-overview`, as well as attachments, links, etc. that don't just pertain to a single year, all went in there. Then I moved that to the "Notes" folder, moved up a level again, and created a MOC called "Work", with links to the benefits MOC. Each time a MOC replaced a folder, I dumped all the notes into the "Notes" folder and deleted the old (now empty) folder.

Since benefits also pertain to our family, I created a "Family" MOC and linked to the benefits in there too. Thinking about family, I moved on to some notes I'd made about our family vacations. All those notes got tagged with `vacation`, and since I already had [metadata properties](https://obsidian.md/help/properties) for trip start and end dates, I created a new base that showed all vacations ordered by date and grouped by year, then included that in a new "Vacation" MOC note with some overarching notes, links to sites about passports, putting mail delivery on hold, etc. That MOC in turn got linked to the "Family" MOC, and everything was moved into the "Notes" folder again.

It took awhile to keep churning through folders (I have quite a few notes), but eventually nearly everything ended up in the "Notes" folder, with just a few top-level MOCs, which link to each other too. Instead of isolated notes under a single folder with few links between them, I now have much more highly linked notes that don't depend on a folder structure. Thanks to bases I can, for example, just create a new note that lists the books in some series I like and then tag it `book-series`, and the right MOC will automatically display it.

![](img-b804a6f21c.webp)

## Leaning on search more

The other part of this is to also use the powerful search capabilities in Obsidian. A very simple example is that if I want to find some vacation notes, I can either click the "Family" MOC above and find a link to family trips in it, or just search `tag:#vacation` to bring up a list of places we've visited.

![](img-bb3f6fbffa.webp)

And if I want to find notes on my health benefits from 2023, I can search by file name or `tag:#health-benefits`, since I'm consistent about both.

![](img-ac648b6eef.webp)

## Start in Drafts, move to Notes, and move on

Although I eliminated most folders, I did create a separate "Drafts" folder and told Obsidian to drop all new notes into it initially. That lets me capture thoughts quickly without wasting time worrying about what folder it belongs in. Later, I can think about where I want to link to it from, whether that's one note or several, and then move it to "Notes" with everything else.

![](img-a8be7c2778.webp)

And that's it. Just a few folders (the Web Clips one is for the [Obsidian Web Clipper](https://obsidian.md/clipper) tool), and a lot of powerful features that make organizing and finding notes go way beyond what a simple folder structure can do!

What about you? Do you keep notes, and have you made any huge changes that alter the way you think about how you organize them?