---
layout: post
title:  "Notes Linux"
date:   2026-01-16 22:01
modified_date: 2026-12-21 05:28
categories: os
lang: fr
---

## Basique mais j'oublie
- `cd -` : revenir au pwd précédent
- `~` ne s'expanse pas entre guillemets. utilise `$HOME` à la place.
  + pareil pour `*`. on peut le mettre hors guillements, par ex. `"Adobe Photoshop 2020/Logs"/*.log`
- `pwd` : chemin actuel
- `ls -d .*/ */` : ls dossiers uniquement
- `sudo !!` : lancer la commande précédente avec sudo
- `time` : avant une commande pour mesurer son temps d'exécution
  + `-v` pour plus d'informations
- `df` : utilisation d'espace disque
  + avec `-H` pour le rendre plus lisible :-p
- `du -hd0 mondossier` : la taille d'un dossier ou fichier
  <br>(`-h` : human readable. `-d0` : depth 0, pareil à `-s` `--summarize`.)
   + `taille=$(du -kd0 "$nom" | cut -f 1)` : si besoin d'avoir juste un chiffre, par ex. pour un script 
     <br>(`-k` : block size 1K, c-à-d kilobits.)
   + `du -h <dir> | grep '[0-9\.]\+G'` ([Ben Collins](https://unix.stackexchange.com/a/125433))
- `wc fichier` : le nombre de lignes, mots, octets d'un fichier
- `swapon --show` : l'état du swap
- `stat monfichier` : les dates, taille, permissions d'un fichier
- `file monfichier` : le type d'un fichier
  + `--mime-type` (ex. `text/plain`)
  + `--mime-encoding` (ex. `utf-8`)
- `find | wc -l` : nombre de fichiers dans le dossier actuel (récursif)
- `find ~/.local/share/icons /usr/share/icons -path '*/mimetypes/*' -iname '*pdf*' -o -iname '*epub*'`
- `find dossier -iname '*.png' -exec feh {} +;` (ouvrir toutes les images png trouvées dans une seule instance feh)
- Trouver un processus
  + `pgrep -x monprocessus` : pid d'un processus par nom exact
  + `ps aux | grep [m]onprocessus` : plus d'informations (cf les titres de colonnes `ps aux | head -n1`), possibilité de chercher par commande (possible aussi avec pgrep en utilisant `-af`)
    <br>les crochets autour de la première caractère permettent d'éviter de trouver le processus du grep aussi (puisque dans le processus grep il va y avoir `[m]onprocessus` qui ne correspond pas au regex).
  + `ps -eo pid,lstart,cmd`
  + `ps -eo args` : arguments de lancement des processus en cours
- `kill [pid]` : tuer gentillement (par pid)
  + avec `-9` ou `-KILL` pour le forcer
- `pkill monprocessus` : tuer gentillement (par nom)
- `sudo strace -p [pid]` : voir ce que fait un processus
  + augmenter longueur des strings affichés : `-s 1000`
  + `sudo cat /proc/[pid]/stack`
  + `sudo gdb -p PID`, `thread apply all bt`
- `systemctl status`
- `systemctl status sshd` : status d'un service particulier (sshd dans ce cas)
- `systemctl list-units --type=service --user --all` : lister services utilisateur
  <br>(c'est agaçant mais faut se souvenir du --user. de même pour `systemctl status monservice` et `journalctl -u monservice`)
- option `-f` (`--follow`) avec journalctl pour voir les messages en direct

### Pipes
- `.. | head -n1` : première ligne
- `.. | tail -n1` : dernière ligne
- `.. | wc -l` : compter les lignes
- `.. | less` : pager (permet de naviguer et chercher la sortie)
  + <kbd>/</kbd> : chercher
  + <kbd>=</kbd> : afficher la position actuelle
  + <kbd>b</kbd> : pageup
- `.. | awk '{print $1}'` : extraire une donnée dans position 1 quand tu as une ligne de sortie avec des données séparées par espace ou tab (avec plusieurs lignes ça extrait la donnée en position 1 de chacune)
- `echo "hi123" | sed 's/.\{3\}$//'` → hi
  <br>(traduction : remplacer 3 caractères avant la fin de ligne par rien)
  <br>version sans besoin d'échapper les accolades (extended regex) : `sed -E 's/.{3}$//`
- `.. | grep -e option1 -e option2` : grep OR
  <br>ou `.. | grep 'option1\|option2`, les guillemets sont nécessaire.
  <br>(cf [n0tes.fr Grep OR AND NOT](https://www.n0tes.fr/2022/10/16/Grep-OR-AND-NOT/))
- `.. | sed -r '$s/(s|m|h|d)$//I'` : supprime s/m/h/d de la fin, insensible à la casse
- `.. | xargs ..` comme moyen d'éviter d'avoir à écrire une boucle `for` ou `while read`
  ```sh
  bspc query -N -n '.window.hidden' | xargs -I{} bspc node {} -g hidden

  # xargs
  bspc query -N -n '.window.hidden' | xargs -I{} echo "{} hidden"
  # boucle for
  for n in $(bspc query -N -n '.window.hidden'); do echo "hidden $n"; done
  # boucle while read
  bspc query -N -n '.window.hidden' | while read -r n; do echo "hidden $n"; done
  # boucle while read avec fichier fifo (permet d'éviter le sous shell)
  while read -r n; do echo "hidden $n"; done < <(bspc query -N -n '.window.hidden')

  # xargs avec plusieurs commandes
  bspc query -D | xargs -I{} sh -c "echo --d:{}; bspc query -N -n .active -d {}"
  ```

### Redirection
- `>` : redirige stdout
  + `1>` est équivalent
  + stdout = fd1 (file descriptor 1)
- `2>` : redirige stderr
  + stderr = fd2 (file descriptor 2)
- (fd0 = stdin)
- `>&1` : redirige vers stdout
- `>&2` : redirige vers stderr
- `quelque_commande > fichier 2>&1` : redirige stdout et stderr vers un fichier (stdout → fichier, puis stderr → stdout)
  + `quelque_commande > /dev/null 2>&1` : utilisé quand on ne veut pas de sortie
  + `quelque_commande 2>&1 | tee ~/log-de-quelque-commande.txt` : utilisé pour avoir la sortie (stdout+stderr) à la fois au terminal et sauvegardé dans un fichier
- `>&3` ou plus : custom
  + `exec 3>"$fichier"` : suit le fichier même s’il est renommé ou supprimé. après tu peux lire avec `<&3` et écrire avec `>&3`
  + `exec 3>"$fifo"` : utile pour garder une connexion persistante au fifo (ouvre le fifo, assigne le descripteur 3 à cette ouverture, et ça reste ouvert tant qu'on ne le ferme pas explicitement ou quitte le shell / sous shell)
    - bloque si pas de lecteurs
    - `exec 3>&-` : fermer fd 3
  + si on redirige vers un fd fermé, on reçoit l'erreur "Bad file descriptor"

### FIFO
[POSIX]
pipe nommé (named pipe). un fichier spécial qui se comporte comme un tube/pipe. les données passent de l'écrivain au lecteur, mais aucune donnée n'est stockée sur le disque. le processus qui écrit bloque jusqu'à ce qu'un lecteur lise (et vice-versa).

Exemple ([Arseny, 2016](https://stackoverflow.com/questions/14648974/should-named-pipes-opened-with-mkfifo-be-closed-and-how#comment65977879_38626343)) :
- terminal 1 : `mkfifo fifo`
  + ça crée un fichier sous pwd nommé "fifo". si un fichier par ce nom existe déjà, ça va échouer.
- terminal 1 : `cat - > fifo`
  + ça bloque
- terminal 2 : `cat fifo`
Maintenant tout ce qu'on entre dans terminal 1 apparaît sur terminal 2, sans que rien ne soit écrit dans le fichier.

Dans un script, il faudrait soit supprimer le fichier, soit le nommer différemment chaque fois, par ex. avec `fifo=$(mktemp -u)` (ça donne un chemin vers un fichier dans /tmp sans le créer) puis `mkfifo "$fifo"`.

### Substitution de processus
[Bash]
- Permet d'éviter un sous shell dans une boucle `while read`.
  <br>Compare :
  ```sh
  count=0
  printf '%s\n' a b c | while read -r; do
      count=$((count+1))
  done
  echo "$count" # -> 0
  ```
  à :
  ```sh
  count=0
  while read -r; do
      count=$((count+1))
  done < <(printf '%s\n' a b c)
  echo "$count" # -> 3
  ```

[cf abs chapitre 22](https://abs.traduc.org/abs-5.3-fr/ch22.html)

### Expansion / substitution
- On ne peut pas mettre directement une substitution de commande (`$(...)`) à l’intérieur d’une expansion de paramètre (`${...}`)
- [POSIX] `$((1 + 1))` : expansion arithmétique
- Bash : `$((++i))` ou `$((i++))`. POSIX : `i=$((i + 1))`
  + pas de `$` dedans. si on en ajoute ça s'expand avant l'expansion arithmétique : `i=1; $(($i++))` → `$((1++))` → erreur
- [POSIX] `${#var}` : longueur d'une variable
- [POSIX] `${var-valeur}` : valeur par défaut si `var` est non définie
  + `:-` : .. vide ou non définie
  + `=` : .. non définie et réaffecte la variable dans ce cas
  + `:=` : .. vide ou non définie et réaffecte la variable
  + `+` : l'inverse de `-`. "valeur" si `var` est définie.
  + `:+` : l'inverse de `:-`. "valeur" si `var` est définie et non vide
  + `?` : erreur si `var` est non définie
  + `:?` : erreur si `var` est vide ou non définie
  + on peut désaffecter une variable (la rendre non définie à nouveau) avec `unset var`
- [POSIX] `${var#motif}` `${var%motif}` : supprime préfixe/suffixe
  + `##` : plus long préfixe correspondant. `a=/par/exemple; echo ${a##/*}` : "exemple"
  + `%%` : plus long suffixe correspondant
- [Bash] `${var:2}` : valeur de `var` du 2e caractère jusqu'à la fin
- [Bash] `${var:2:5}` : valeur de `var` du 2e caractère jusqu'au 5e
  + on peut aussi donner des valeurs négatives pour indiquer une position par rapport à la fin. `-5:-2` : du caractère 5 avant la fin jusqu'à 2 avant la fin. mais attention, si le premier `:` est suivi par `-` ça va être pris comme `:-` (valeur par défaut ou non définie) alors il faut les séparer : `${var: -5:-2}`
    - ça ne marche pas pareil avec les args (`$@`) et les tableaux. avec une variable, `0:-1` donne tous les caractères sauf le dernier. avec args, `1:-1` ou `0:-1` entraîne une erreur "substring expression < 0", car là le deuxième paramètre est pris comme la longueur et devrait en conséquence être positif.
- [Bash] `${var/ancien/nouveau}` : remplacement d'une partie de la valeur, comme sed.
  + `//` : remplacer toutes les occurrences
  + `/#` : préfixe
  + `/%` : suffixe
- [Bash] `${var^} ${var,}` : conversion en majuscules ou miniscules, ou seulement une partie si suivi par un motif
  + `^^` `,,` : remplacer toutes les occurrences
  + [POSIX] `tr '[:lower:]' '[:upper:]'`
- [Bash] `${var@U}` : conversion en majuscules
  + `u` : conversion du premier caractère en majucule
  + `L` : conversion en miniscules
  + `Q` : quoted. comme `printf "'%s\n'" "$var"`
  + `K` `k` : comme `Q` mais pour un tableau donne aussi les indices
  + `E` : expansion des séquences d'échappement, comme si la valeur était entre `$''`
  + `P` : expansion des [séquences d'échappement du prompt](https://www.gnu.org/software/bash/manual/html_node/Controlling-the-Prompt.html)
  + `A` : donne la commande pour recréer la variable
  + `a` : attributs bash
    - rien : variable normale, `a` : tableau indexé, `A` : tableau associatif, `i` : int / un entier (mais seulement si déclarée explicitement avec `declare -i`), `x` : exportée (transmise aux processus fils comme env), `r` : readonly. une variable pourrait avoir plusieurs attributs.
    - `declare -ir var=3; echo ${var@a}` : ir
- [Bash] `${!var}` : expansion indirecte ; la valeur de `var` est prise comme le nom d'une autre variable, et le résultat est la valeur de celle-ci.
- [Bash] `${!a*}` / `${!a@}` : liste les variables dont le nom commence par "a"
- [Bash] `${!arr[@]}` / `${!arr[*]}` : indices du tableau `arr`
- [Bash] `${@:1:3}` : arguments 1-3
- [Bash] `${@:$#}` : dernier argument
  + (`$@` : tous les paramètres [cf aussi `$*`], `$#` : le nombre de paramètres)
  + [POSIX] `eval last="\$$#"` ([Anders](https://stackoverflow.com/a/54271792/18396947))
- [Bash] `${@:1:$# - 1}` : tous les arguments sauf le dernier
  + l'espace entre le `#` et `-` est nécessaire pour zsh
  + les args commencent par 1 car 0 est le nom du script
  + [Bash] `${*%${!#}}` : souvent le même résultat mais ça ne fait pas la même chose. supprime la valeur du dernier argument de la fin de tous les arguments. `1 2 3 4` → `1 2 3`, `14 24 34 4` → `1 2 3`.
  + [POSIX] ``eval set -- `awk 'BEGIN{for(i=1;i<'$#';i++) printf " \"$%d\"",i;}'` ``, puis `$@` va avoir tous les arguments sauf le dernier ([Anders](https://stackoverflow.com/a/54271792/18396947))

### Boucles
- POSIX : `for arg in "$@"; do echo $arg; done`
- Bash : `for ((i=0; i<10; i++)); do echo $i; done`  
  POSIX : `i=0; while [ $i -lt 10 ]; do echo $i; i=$((i+1)); done`
- Bash : `while IFS= read -r -d '' fh; do f="${fh#* }"; echo "$f"; done < <(find */*.png -maxdepth 1 -type f -printf '%T@ %p\0' | sort -zn)`

### Opérateurs de tests
liste non exhaustive, car il y a en a plein que je n'utilise jamais
#### Unaires (prennent un seul opérande)
- `-z` : vide
- `-n` : non vide
- `-f` : fichier (réel ; pas FIFO / pseudofichier)
- `-d` : dossier
- `-e` : existant (fichier, dossier, ou FIFO / pseudofichier)
- `-r` : accessible en lecture
- `-w` : accessible en écriture
- `-x` : exécutable
- `-s` : fichier existe et il contient des données (taille non zéro)
- [Bash] `-S` : socket
#### Binaires
- `=` : ==
- `-gt` : >
- `-ge` : >=
- `-lt` : <
- `-le` : <=

### Pas POSIX
Tableaux, exposants, modulo, certaines substitutions de variables (syntaxe `:1:2` [slicing], `/` [remplacement], `^` [conversion en majuscules], `,` [.. miniscules], `!` [expansion indirecte])

Substitution de processus (`>(command_list)`, `<(command_list)`)

Redirections dans une substitution de commande
- Bash : `< $file wc -l`
  + POSIX : `wc -l < $file`
- Bash : `var=$(< "$file")`
  + POSIX : `var=$(cat "$file")`

Pas de regex, mais il y a les motifs de globbing `*` `?` `[abc]` `[!abc]`.

Il y a heredocs (`<<`) mais pas de herestrings (`<<<`)

## Saisie
- USER_PW="$(systemd-ask-password "Enter password:")"

## Raccourcis shell
- M-backspace : supprimer mot précédent ←
- C-u : supprimer tout avant curseur ←
- C-k : supprimer tout après curseur →
- C-r : rechercher dans l'historique
- C-s : figer (stop / suspend output)
  + souvent appuyé par accident, à un point de devenir un mème dans la communauté
- C-q : défiger
- C-a / C-e : début/fin de ligne
- C-c : arrêter le programme en cours d'exécution (keyboard interrupt)
- C-z : suspend
  + fg pour revenir
  + bg pour le faire tourner en arrière plan
- C-d : envoyer "fin de fichier"
  + par ex. pour arrêter un `cat -`
  + avec ranger ça sert à revenir à ranger après S
  + avec rien en cours, le terminal se ferme

## Débogage
- `journalctl --no-pager --since "1 hour ago"`
  + `-p err..alert` pour limiter aux messages d'erreur, critiques, et d'alerte
  + `-k` dmesg
- `strings -n 8` : pour voir des journals tronqués
- `sudo dmesg -HP` : messages du noyau (kernel ring buffer) human readable, no pager
  + ça ne montre que le boot actuel, pour les précédents utilise journalctl avec `-k` et `-b -1` pour le boot précédent
- `coredumpctl list --no-pager` : liste de crashs. même si la génération de coredumps est désactivée.
  <br>l'affichage dépend de la taille de la fenêtre alors je mets mon terminal en plein écran avant.
- `ss -tulpn` : afficher les ports ouverts
- cf [Basique mais j'oublie] (notamment strace, stack)

### Xorg
- Les logs pour une session non-root se trouve dans `~/.local/share/xorg`. Si X est en cours, `Xorg.0.log` est le log de la session actuelle, et `Xorg.0.log.old` de la précédente.
  <br>Ou un autre numéro au lieu de 0 ; [ArchWiki](https://wiki.archlinux.org/title/Xorg) : «The logfiles are of the form Xorg.n.log with n being the display number.»
- Il y a aussi la sortie stdout et stderr à considérer. Certaines distributions la mettent dans `~/.xsession-errors`. La plupart des messages qui y apparaissent figurent également dans le log Xorg. Ce qui est important de vérifier est le début et la fin.
  <br>`startx > ~/.xsession-errors 2>&1`

## Gestion des processus
- top
  + `>` `<` : changer colonne par laquelle trier (CPU par défaut, `>` une fois trie par MEM)
- pkill onedrive
- pstree | grep onedrive
- cf [Basique mais j'oublie] et [Débogage]

## pacman
[wiki](https://wiki.archlinux.org/title/Pacman_(Fran%C3%A7ais))
- `sudo pacman -S paquet1 paquet2 ...` : installer
- `sudo pacman -R paquet1` : supprimer
  + `-Rs` et les dépendances sauf celles requises par d'autres paquets ou installées explicitement
- `pacman -Qe` : afficher les paquets qu'on a installé explicitement. sans le `e` pour afficher tout.
- `pacman -Qi [nom]` : afficher des informations sur un paquet, notamment ses dépendances. `-Ql` pour afficher les fichiers. `-Qk` pour afficher le nombre de fichiers.
- `pacman -Qm` : afficher les paquets étrangers (AUR)
- `grep [nom] /var/log/pacman.log` : dates d'installation / mise à jour

## DPMs
- désactiver : xset -dpms
- xset s off -dpms
- xset dpms 0 0 0
- éteindre écran : xset dpms force off

## Disques
- lister :
  + lsblk
  + lsblk -o NAME,MODEL,SERIAL,TRAN,SIZE,MOUNTPOINTS
- surveiller :
  + sudo dmesg
  + udisksctl status
  + udisksctl monitor
  + sudo busctl monitor org.freedesktop.UDisks2
  + dbus-monitor --system "interface='org.freedesktop.UDisks2'"
- udisksctl mount -b /dev/sdXN
  + read-only : sudo blockdev --setro /dev/sdX; udisksctl mount -b /dev/sdXN -o ro
- udisksctl unmount -b /dev/sdXN
- udisksctl power-off -b /dev/sdX
- ou caja eject

si unmount échoue :
- lsof | grep "/chemin/de/montage"
- puis tue le processus que ça renvoie (avec `kill -9` si `kill` n'est pas suffisant)

si power-off/eject échoue :
- echo 1 | sudo tee /sys/block/sdX/device/delete
- puis vérification avec lsblk

rappel :
- le disque ne doit pas être déplacé tant que connecté à l'alim ; non seulement à l'ordi, à l'alim ! avant tout déplacement, unmount tout (vérification avec lsblk mountpoints), power-off, vérification disque s'est arrêté, déconnection alim / mettre sur off, puis retirer le câble à l'ordi.
- éventuellement `sudo sg_sync` de `sg3_utils` après unmount et avant power-off

clear ntfs dirty flag :
- Sous Windows (recommandé) : chkdsk /f X:
  + il y a des risques là aussi ; si le disque se déconnecte pendant le processus, il pourrait devenir impossible à monter. sans le `/f` fait le scan en mode readonly qui ne risque pas ça mais ne clear pas le dirty flag.
- ~~Sous Linux (dangereux) : sudo ntfsfix -d /dev/sdXN~~

sur un système avec un ssd, il est conseillé de lancer une fois par semaine :
- sudo fstrim -av
[https://www.linuxtricks.fr/wiki/linux-lancer-un-trim-sur-le-disque]

incertain :
- hdparm -y
- réglage particulier préconisé pour les disques western digital green sous linux (cf [hdparm section 3.6](https://wiki.archlinux.org/title/Hdparm_(Fran%C3%A7ais)))
- après plantage / coupure, une vérification d'erreurs du système de fichiers (filesystem errors) est automatiquement effectuée pour les disques internes. comment faire pareil pour les périphériques de stockage externes ? (fsck ? sans monter)

## Wacom
- stylus=$(xsetwacom list devices | awk '/stylus/{print $8}')
- xsetwacom set "$stylus" Mode Relative
- xsetwacom set "$stylus" Mode Absolute
- xsetwacom set "$stylus" Rotate cw
  + mode vertical (boutons en bas)
- xsetwacom set "$stylus" Rotate ccw
  + mode vertical inversé (boutons en haut)
- xsetwacom set "$stylus" Rotate none
  + normal
- xsetwacom set "$stylus" Rotate none
  + inversé
- xsetwacom set "$stylus" Area 14494 0 30210 27940
  + proportions pour mode vertical
- xsetwacom set "$stylus" Area 0 0 44704 25146
  + proportions pour mode horizontal
- xsetwacom set "$stylus" Threshold 800
  + la pression nécessaire pour un clic

## Fichiers
- Commande pour lister les fichiers avec date de création et modification, triés par création (birth) :
  ```bash
  alias lshorodatage='shopt -s dotglob && stat * --format "%.16w %.16y %n" | sort -n'
  ```
- Partager le dossier courant sur le réseau local :
  python -m http.server

## 7z
- 7z x archive -odossier
  + sans espace entre le `-o` et le chemin vers lequel extraire
  + ça marche même si le dossier n'existe pas
- 7z x archive "rootdir/sous-dossier/" -odossier

## ffmpeg
- ajouter des chapitres à une vidéo existante sans réencondage : `ffmpeg -i in.mp4 -f ffmetadata -i chapters.txt -map 0 -map_metadata 1 -map_chapters 1 -c copy out.mp4`
- vérifier chapitres : `ffprobe -v error -show_chapters -of json out.mp4`
- sans chapters.txt : `<(commandepourgenererleschapitres)` ou `-` et passer le ffmetadata via stdin

combiner vidéos sans réencodage :
1. créer un fichier txt où chaque ligne indique un chemin vers une vidéo dans le format suivant : `file 'chemin/vers/fichier1'`
  + s'il y a un `'` dans le chemin, remplacer avec `'\''`
2. ffmpeg -f concat -safe 0 -i list.txt -c copy résultat

## yt-dlp
lister vidéos d'une chaîne (cf manpage pour les champs disponibles)
- `yt-dlp --flat-playlist --print "%(timestamp>%Y-%m-%d|?)s %(title)s %(duration_string)s - %(id)s" "https://www.youtube.com/@lcpassembleenationale/videos"`
- à priori `--extractor-args "youtube:lang=fr"` pour éviter que certains titres soient traduits en anglais mais ça ne fonctionne pas
- limiter par date : `--dateafter today-14day`
  + `--break-on-reject` pour arrêter le parcours dès qu'une vidéo ne passe plus le filtre de date
  + mais malheureusement ça ne fonctionne pas car pas de upload date
- limiter par quantité : `--playlist-end 100`
- limiter par durée : `--match-filter "duration > 1200"`
- des champs alternatifs séparés par une virgule : `%(timestamp>%Y-%m-%d,upload_date,release_timestamp,release_date,release_year,modified_timestamp,modified_date|?)s`
- `id`, `title`, `fulltitle`, `ext`, `alt_title`, `description`, `display_id`, `uploader`, `uploader_id`, `uploader_url`, `license`, `creators`, `timestamp`, `upload_date`, `release_timestamp`, `release_date`, `release_year`, `modified_timestamp`, `modified_date`, `channel`, `channel_id`, `channel_url`, `channerl_follower_count`, `channel_is_verified`, `location`, `duration`, `duration_string`, `view_count`, `concurrent_view_count`, `like_count`, `dislike_count`, `repost_count`, `average_rating`, `comment_count`, `save_count`, `age_limit`, `live_status`, `is_live`, `was_live`, `playable_in_embed`, `availability`, `media_type`, `start_time`, `end_time` (liste non exhaustive)

## sqlite3
- sqlite3 'file:chemin?mode=ro'
- ; à la fin de chaque commande sql
  + SELECT * FROM nom;
  + PRAGMA table_info(nom);
- .tables
- .mode line -limits off
- .mode --list
  + available modes: ascii box c column count csv html insert jatom jobject json line list markdown off psql qbox quote split table tabs tcl batch tty
- .quit

## Termes
- PAM : [Linux Pluggable Authentication Modules](https://wiki.archlinux.org/title/PAM). En dehors de Linux c'est un terme plus général qui veut dire gestion des accès privilégiés (Privileged Access Management)
- seat : TODO. qqch à voir avec VTs et qu'est-ce qui peut utiliser un tel ou tel VT ?
  <br>[article qui l'explique](https://dvdhrm.wordpress.com/2013/08/24/session-management-on-linux/) mais je ne comprends pas tout à fait
- VT vs tty ?
- DRM
- fbdev
- evdev
- fd : file descriptor
- ioctl
- sysfs
- dbus
- ibus
- sysrq
  + « nous pourrions faire en sorte que logind écoute les touches sysrq spéciales qui désactivent la session en cours et activent la console d'urgence. » [dvdhrm](https://dvdhrm.wordpress.com/2013/07/08/thoughts-on-linux-system-compositors/) (fin de #2)

### Pas spécifique à Linux
...

## Recettes
### Utilisateur
#### Faire fonctionner le bouton d'alimentation
1. `sudo nano /etc/systemd/logind.conf`
2. Décommenter `HandlePowerKey=poweroff`
   - <kbd>Ctrl F</kbd> HandlePowerKey
   - Supprimer le `#` au début de la ligne
3. Sauvegarder (<kbd>Ctrl O</kbd>)

Le bouton d'alimentation n'est pas traité sur Arch Linux par défaut et il est important de le configurer, car un arrêt brutal peut corrompre des données. Ça arrive de devoir appuyer sur le bouton à cause d'un blocage autrement irrécupérable.

C'est systemd qui le gère.

Dans `/etc/systemd/logind.conf` tout est commenté par défaut. Décommente `HandlePowerKey=poweroff`. Tu y peux aussi configurer ce qui arrive avec d'autres boutons de contrôle système (Reboot, Suspend, Hibernate) et LidSwitch.

cf [ArchWiki : Power managemnt : ACPI events](https://wiki.archlinux.org/title/Power_management#ACPI_events)

#### Déplacer une fenêtre avec précision
```bash
# la fenêtre active
xdotool getwindowfocus windowmove 635 339
# ou :
wmctrl -r :ACTIVE: -e 0,500,500,-1,-1
# (les -1 veulent dire ne pas changer la taille)

# fenêtre par classe ou nom, où Peek est le nom de ma fenêtre
xdotool search --class Peek windowmove %@ 635 339 windowsize %@ 657 377
# ou :
wmctrl -r Peek -e 0,635,339,657,377

# liste des fenêtres avec IDs, classes, titres
wmctrl -lx
```
et avec `-lG` il y a aussi la géometrie de fenêtres, mais ce n'est pas exactes sous bspwm, cf [bspwm: La position d'une fenêtre](#la-position-dune-fenêtre)

#### Symlink
Voici quelques symlinks que j'utiliser pour pouvoir syncer facilement des données importantes avec [onedrive](https://github.com/abraunegg/onedrive) :
``` bash
# Dossier Dropbox sur un dual boot (changes nom d'utilisateur `pm`)
sudo ln -s /media/Windows/Users/pm/Dropbox/Apps ~/OneDrive/pnotes

# Backups de favoris firefox (change le chemin avec ton propre que tu peux voir dans `about:profiles` sur firefox)
sudo ln -s /home/pm/.mozilla/firefox/4afxl8gu.default-release/bookmarkbackups/ ~/OneDrive/backups/bookmarkbackups

# Site, pour ne pas perdre des changements en cours
sudo ln -s /media/Windows/Users/pm/dev/reps/plu5.github.io ~/OneDrive/backups/reps/plu5.github.io
```

{% include note.html content="
> [!NOTE]
> Je garde pas mal de mes données sur une partition ntfs pour pouvoir les accéder depuis n'importe quel système d'exploitation, car Linux supporte ntfs mais Windows ne supporte pas ext4.
>
> Il faut aussi noter que ça pourrait arriver qu'un dossier créé sous Windows ne soit pas accessible sous Linux. Ça arrive quand il y a une étiquette particulière [TODO: écrire davantage, cf log 4e]. ça m'a arrivé avec mon dossier Dropbox après une mise à jour de ce dernier. Ma solution était de déconnecter et réconnecter et le laisser renommer le dossier et en créer un nouveau, puis quitter avant que ça ne sync, déplacer le contenu du vieux dossier dans le nouveau, et relancer. Il se rend compte assez rapidement que tout est là et revient en mode veille. Il y a aussi [un plugin](https://github.com/nc-36/ntfs3g-onedrive-plugin) (cf [article par kaaya108](https://kaaya108.wordpress.com/2025/01/07/para-tener-acceso-en-linux-a-la-carpeta-de-dropbox-en-windows/)) pour pouvoir accéder des dossiers avec cette étiquette quand même mais il n'est pas maintenu.
" %}

{% include note.html content='
> [!NOTE]
> De mettre un dépôt git dans onedrive peut être aussi problématique, [j\'ai eu des problèmes](/devlog/4-bad-head) avec la disparition/renommage des objets git, ce qui « corrompre » le dépôt. Donner la priorité aux fichiers locaux avec l\'option `local_first` pourrait aider.
' %}

#### Se connecter au réseau hotspot du téléphone
1. `systemctl start usbmuxd`
2. Connecter le téléphone
3. Déverrouiller le téléphone et 'Trust This Computer'
4. Le réseau est considéré comme filaire (wired) et prioritaire sur le wifi

#### Cacher une icône tray
- `xdotool search --class [class]`
  + ou bien `--name [name]`
- la bonne fenêtre va être 10x10 avec XY absolus qui correspondent à la position de l'icône sur l'écran, on peut vérifier chaque id avec une commande comme : xwininfo -id [id]
  + souvent la dernière dans la liste des résultats. dans ce cas pour le faire dans une seule commande : `xdotool windowunmap $(xdotool search --class [class] | tail -n 1)`
- xdotool windowunmap [id]
- pour la faire revenir : xdotool windowmap [id]
- cf [man xdotool](https://man.archlinux.org/man/xdotool.1.en)

### bspwm
#### La position d'une fenêtre
flottante :
```bash
# où "Peek" est le nom de ma fenêtre
wid=$(wmctrl -l | grep Peek | awk '{print $1}'); bspc query --node $wid --tree | jq .client.floatingRectangle
```
si non flottante, juste `.rectangle`

#### Polybar couvre un truc en plein écran
```sh
xdo above -N "Polybar" -t $(xdo id -N Bspwm -n root)
```

### Script
#### Faire quelque chose seulement si l'utilisateur a la commande
``` bash
has_paplay=$(command -v paplay >/dev/null 2>&1 && echo true)
[ $has_paplay = true ] && paplay "/usr/share/sounds/freedesktop/stereo/complete.oga"
```

#### Parcourir les lignes d'un fichier
```bash
while read line; do
  echo $line
done < .bashrc  # ou n'importe quel fichier après le <
```

#### Parcourir les lignes de sortie d'une commande
```bash
ls -a | while read line; do   # ou n'importe quelle commande avant le |
  echo $line
done
```

#### Parcourir les noms de fichiers
```bash
for f in *; do
  echo $f
done
```
exclure les sous dossiers en testant la condition `[ -f "$f" ]`

Pour le faire recursivement, utiliser `find` :
```bash
find . | while read f; do
  echo $f
done
```

## Problèmes avec mon système
### X
- Fuite de pixbufs
- Figement irrécuperable si je change à un autre tty puis reviens au tty de X
- `xrdb ~/.Xresources` rarement tue le serveur X
- `sudo udevadm trigger` tue le serveur X

## Références
- [Arch Wiki](https://wiki.archlinux.org/title/Main_page_(Fran%C3%A7ais))
- [GNU Bash Reference Manual](https://www.gnu.org/software/bash/manual/bash.html)
- [The Rad Lectures](https://www.youtube.com/watch?v=8Oz4CIB4YjU)

{% include fin.html %}
