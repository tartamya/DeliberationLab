# From a Problem to a Shortlist: Inside the Invention Tab

Most good inventions begin not with a flash of genius but with a clearly stated problem, many attempts at answering it, and the patience to discard most of them. The Invention tab of the Deliberation Lab is built around this ordinary truth. A panel of AI "seats" proposes ideas from different angles and borrows from one another; the ideas are checked against published literature; and you get a short, reasoned shortlist. The tab does not invent on your behalf. It widens the field quickly, then narrows it honestly.

## Start with the kind of invention

Seven kinds come built in: a physical product or device; a process or method; a material or formulation; software, an algorithm or a system; a research hypothesis or experiment; a service or business model; and a social or policy intervention. Each kind decides which questions the brief asks, what detail every idea must give (components for a device, steps for a process) and which seats sit on the panel. If none fits, describe your own kind in a sentence; the app drafts a profile that you can save for later.

## The problem, and what to do when you do not have one

The problem should say what needs solving, for whom, and why today's answers fall short. Describe the job to be done, not a solution: "keep vaccines between 2 and 8 °C for three days without grid power" invites far more varied ideas than "design a better solar fridge".

In real life, though, one often has material rather than a crisp problem: a pile of complaints, a field report, a research paper. Leave the problem box empty and attach the documents. The judge (more on it below) frames the problem itself, backs it with quotes checked against the documents, and lists other problems they raise so that you can switch. The statement lands in the problem box for you to edit, and the report notes that it was framed from the documents.

## The brief

A "judge" model does the neutral work: it drafts the brief, merges duplicates and compares ideas with the literature, but never proposes ideas or votes. The brief has a few fields for the kind of invention and a numbered list of needs, trade-offs, failed attempts and hard limits. Untick, edit or add as you like; the seats see exactly what is on screen, so time spent here pays off.

## The seats and their methods

Six seats can take part: the Analogist, the Combiner, the Constraint-breaker, the Engineer, the User advocate and a cost-and-scale seat. Each uses two or three of twelve structured methods. Three come from TRIZ, Altshuller's theory of inventive problem solving: trade-off resolution through the separation principles, the 40 inventive principles, and the Ideal Final Result. Others are Systematic Inventive Thinking, biomimicry ("how does nature do it?"), SCAMPER, cross-domain analogy, the morphological matrix, constraint relaxation, combination and subtraction. For research questions, two seats use Platt's strong inference instead: rival hypotheses and the crucial experiment that tells them apart. Seats are spread across the AI providers you tick, because different models give more different ideas. A **Shuffle providers** button deals the same providers to different seats; each seat keeps its angle, and only the model behind it changes.

## Round one and round two

In round one every seat works alone, producing three ideas by default, each explaining how it works and naming the one element its author believes is new.

Round two is cross-pollination. Every seat now sees the whole pool, with its own ideas marked. Its first new idea must combine an assigned pair: two ideas by other seats, chosen to be as unlike each other as possible, since distant combinations are where genuinely new things come from. Its other ideas aim at needs no idea has addressed yet. Each seat also switches to a different model for this round, so the pool is reworked by fresh eyes. A combination is credited to the authors of the ideas it builds on, who therefore cannot vote for it.

## Duplicates and prior art

The judge merges ideas that share the same working principle, crediting every seat involved. It then writes search queries for each idea, the app searches Crossref, Semantic Scholar and, where available, OpenAlex, and the judge compares each idea with what was found.

One rule is firm: an idea is marked "anticipated" only when the judge offers a quote that is actually found in the published record. Without that proof, the strongest verdict is "close prior art". The judge's own view that an idea is established lowers its novelty score but can never mark it anticipated. "No close match" means only that nothing close turned up, not that the idea is new. Patents are not searched yet, which matters most for devices.

## Votes and the shortlist

Each seat ranks its top five ideas, never its own and never those built on its own. The score is 60 per cent votes and 40 per cent novelty, and anticipated ideas are never shortlisted. You have the final word: any idea can be added to or removed from the shortlist by hand.

## Your own combinations

Sometimes you spot ideas that clearly belong together. After a run you can select two to four of them, choose which seat should combine them, and add a direction such as "use the sensor of the first with the pricing of the second". The new idea is checked for duplicates and prior art, but it is not voted on, as a late vote could not be compared fairly with the main one. It stays unranked, and you decide whether to shortlist it.

## Reports, cost and time

The Markdown report gives the brief, every shortlisted idea in full, a table of all ideas and the limits of the method; a CSV file lists every idea for Excel or R. With six seats and default settings, a run makes about 47 AI calls for some 26 ideas; the first real runs took about six minutes and cost well under a dollar. Everything runs in the background, with a progress bar beside the button you clicked.

## Confidentiality and honesty

Your problem and ideas go to the AI providers you choose, and search terms go to the literature services. For anything you may wish to patent, keep a dated record first and prefer providers whose terms do not allow training on your inputs.

The early runs were candid: most ideas turned out to be variants of known approaches. That is not a failure; it is honesty. The Invention tab gives you breadth with evidence. Deciding which ideas are truly non-obvious and workable is the job of the next phases, which will add claims, challenges, feasibility audits and test plans.
