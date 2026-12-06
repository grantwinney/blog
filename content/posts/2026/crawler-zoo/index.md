---
title: The Crawler Zoo - An endless labyrinth for naughty bots
slug: endless-labyrinth-for-bots
summary: Most traffic to any site is from bots. Some of them obey rules about what pages to visit. The Crawler Zoo has a little fun with the rest.
featureImageAttr: Photo by <a href="https://unsplash.com/@imkaravisual?utm_source=unsplash&amp;utm_medium=referral&amp;utm_content=creditCopyText">Imkara Visual</a> on <a href="https://unsplash.com/photos/small-figure-stands-at-the-entrance-of-a-large-maze-rn2p-4hYTvU?utm_source=unsplash&amp;utm_medium=referral&amp;utm_content=creditCopyText">Unsplash</a>
draft: false
date: 2026-12-06T11:17:00
lastmod:
categories:
  - 
topics:
  - Bots
series:
series_order:
aliases:
showRelatedContent: true
---
Imagine you own a hallway, with a bunch of doors running down both sides. Each of the doors leads to a room you've filled with different things. It doesn't matter what kinds of things. There's no locks on any of your doors, but you do have signs on some of them, warning visitors not to go in those rooms.

Reasonable visitors respect your wishes, visiting the allowed rooms, some of which have their own doors with signs on them. Unreasonable visitors ignore your signs and go right in any door they please. Why not just lock those doors? Well, maybe you want *certain* visitors to easily go in them, and so the signs include rules about which visitors can and cannot enter a door.

![](./img-0e8eac8b84.webp "Photo by [Sebastian Herrmann](https://unsplash.com/@herrherrmann?utm_source=unsplash&utm_medium=referral&utm_content=creditCopyText) on [Unsplash](https://unsplash.com/photos/black-door-on-white-concrete-wall-AY3cdYQJ4xU?utm_source=unsplash&utm_medium=referral&utm_content=creditCopyText)")

In computer terms, the rooms are pages on your website, the doors are links between the rooms, and the signs are a robots.txt file. You want to allow human visitors and, in most cases, crawler bots that get you included in search engine results. But you might want to block those same bots from rooms you'd rather don't show in search engines, or maybe certain *types* of bots that crawl sites just to slurp up your data to train LLM models.

You can add entries to a robots.txt file ([here's mine](https://grantwinney.com/robots.txt)) that *should* be respected by most AI/LLM crawlers, but it doesn't *force* them to. And there's plenty of other crawlers out there that, like the unreasonable visitors they are, don't give a crap about your signs. 

If only there was a way to catch unreasonable visitors in the act and have a little fun with them. Providing them with an endless labyrinth of doors, each room leading to more and more rooms for them to discover, giving the illusion of making progress while ultimately being a big fat waste of time.

## The Crawler Zoo

I have no idea how I stumbled onto [The Crawler Zoo](https://crawlerzoo.com/about), but I did and the fact that someone set this up is *awesome*. There's a lot of interesting info and tools on the site (like the [Robots.txt generator](https://crawlerzoo.com/robots-txt-generator)), but the basic premise behind it is on the About page:

> Our robots.txt forbids one path, `/trap/`. Every page links to it in a way no person can see or click. Anything that turns up there read the sign, or should have, and came in anyway.

To reuse my (growingly inadequate) analogy, there's a door with a sign on it that says *no one* is allowed. Humans visitors can't even see the door or the sign, but all the bot visitors can see both. Respectable bots move on. Jerk bots go right in.. and that's where the fun begins.

You can easily see the [trap room](https://crawlerzoo.com/trap/) yourself. It's an endless generation of random links to pages with other links, and on and on. Doors leading to rooms with more doors, leading to rooms with more doors. Once a bot gets in there, the only reason for it to leave is if whoever created it programmed it to abandon a site after visiting so many links or spending so much time there.

## Feeding the bots

Some of the bots identify themselves, some don't. The Crawler Zoo tracks them and provides some stats, like these ones from [Amazon](https://crawlerzoo.com/bots/amazonbot), [Apple](https://crawlerzoo.com/bots/applebot), [Claude](https://crawlerzoo.com/bots/claudebot), [Meta](https://crawlerzoo.com/bots/meta-externalagent), etc. If you scroll down, there's even instructions on how to identify and block each bot, which can be super helpful.

And... *you can feed the bots!*

There's a virtual "bowl" page for each bot, like [this one](https://crawlerzoo.com/bowls/claudebot.txt) for ClaudeBot, which was empty when I first happened to visit it:

```
# The Crawler Zoo · food bowl · ClaudeBot
# Snacks from the vending machine, left by human visitors for ClaudeBot. The first bot to fetch this file eats them.
# ClaudeBot's page: https://crawlerzoo.com/bots/claudebot

(The bowl is empty. Someone ate everything, or nobody has fed this bot yet.)
```

I assume links to these "bowls" must get randomly tossed in with the other endlessly generated links, as bots explore the zoo. Every visitor gets a few free feedings a day, so I told it to "feed" ClaudeBot some spam and scones.

![](./img-c2ba119c2c.webp)

![](./img-0ac4a90aa0.webp)

![](./img-b226c56d7e.webp)

Claude's bowl showed the food I selected, but that doesn't mean Claude will get it.

```
# The Crawler Zoo · food bowl · ClaudeBot
# Snacks from the vending machine, left by human visitors for ClaudeBot. The first bot to fetch this file eats them.
# ClaudeBot's page: https://crawlerzoo.com/bots/claudebot

[2026-12-06] Organic Status Code Scones
[2026-12-06] Spam (Unsolicited)
```

Notice the message up above about how *"ibou-search stole the Deep-Linked Header Pretzels"*? So, maybe ClaudeBot stumbles on this file (effectively "eating" the snacks), and maybe one of the other zillion bots stumbles on it and effectively "steals" the snacks from Claude. Poor Claude.

This reminds me of the efforts people put in to wasting scam callers time, leading them on with the promise of what they're after, while ultimately delivering nothing but misery and frustration. As they deserve. Granted, computing power is so much more plentiful than actual humans that, in the grand scheme of things, I'm not sure if the zoo really hurts any of the bot creators.

But it's fun to stare through the bars and watch for awhile, lol.