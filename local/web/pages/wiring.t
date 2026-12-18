How web.yml wires the deployment. The web job says which commit it built and uploads the site alone,
only while the repository asks for the publication:

  $ yml=../../../.github/workflows/web.yml
  $ job() { awk -v job="  $1:" '$0 == job { on = 1; print; next } on && /^  [^ ]/ { exit } on' $yml; }
  $ step() { job $1 | awk -v first="$2" '/^      [-#]/ { on = index($0, first) > 0 } on'; }
  $ job web | sed -n '/^    outputs:/,/^    steps:/p'
      outputs:
        sha: ${{ steps.head.outputs.sha }}
      steps:
  $ step web 'actions/checkout'
        - uses: actions/checkout@v7
          with:
            ref: ${{ github.sha }}
            submodules: true
            persist-credentials: false
  $ step web 'The commit built'
        - name: The commit built
          id: head
          run: echo "sha=$(git rev-parse HEAD)" >> "$GITHUB_OUTPUT"
  $ step web 'Site for Pages'
        - name: Site for Pages
          if: github.ref == 'refs/heads/main' && vars.PAGES_PREVIEW == 'true'
          uses: actions/upload-pages-artifact@v5
          with:
            path: _build/web/site
  $ grep -c 'uses: actions/upload' $yml
  1

The deploy job runs under the same condition, with these permissions and no more. It checks out that
commit, so that the gate script is there, gives the gate the same value and deploys only what the gate
approves:

  $ job deploy
    deploy:
      needs: web
      if: github.ref == 'refs/heads/main' && vars.PAGES_PREVIEW == 'true'
      runs-on: ubuntu-24.04
      # the gate may wait three hours for the other workflows
      timeout-minutes: 200
      permissions:
        contents: read
        actions: write
        pages: write
        id-token: write
      concurrency:
        group: pages-${{ github.ref_name }}
        cancel-in-progress: false
      environment:
        name: github-pages
        url: ${{ steps.deployment.outputs.page_url }}
      steps:
        - uses: actions/checkout@v7
          with:
            ref: ${{ needs.web.outputs.sha }}
            persist-credentials: false
        - name: Gate
          id: gate
          env:
            SHA: ${{ needs.web.outputs.sha }}
            GH_TOKEN: ${{ github.token }}
          run: local/scripts/pages-gate.sh
        - name: Deploy
          id: deployment
          if: steps.gate.outputs.approved == 'true'
          uses: actions/deploy-pages@v5
